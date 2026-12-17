# R/mod_inventory_planning.R
# General-purpose Inventory Planning module (Excel/CSV upload + manual input)
library(shiny)
library(ggplot2)

# ==============================================================================
# SHARED HELPERS
# ==============================================================================
inv_time_units <- c(
  "Day"   = "day",
  "Week"  = "week",
  "Month" = "month",
  "Year"  = "year"
)

inv_unit_label <- function(u) {
  switch(u,
    "day"   = "days",
    "week"  = "weeks",
    "month" = "months",
    "year"  = "years",
    u
  )
}

inv_rate_to_annual <- function(val, unit, work_days) {
  mult <- switch(unit,
    "day"   = work_days,
    "week"  = 52,
    "month" = 12,
    "year"  = 1,
    1
  )
  val * mult
}

inv_duration_to_years <- function(val, unit, work_days) {
  div <- switch(unit,
    "day"   = work_days,
    "week"  = 52,
    "month" = 12,
    "year"  = 1,
    1
  )
  val / div
}

inv_years_to_unit <- function(val_yr, unit, work_days) {
  mult <- switch(unit,
    "day"   = work_days,
    "week"  = 52,
    "month" = 12,
    "year"  = 1,
    1
  )
  val_yr * mult
}

inv_ceil_safe <- function(x) {
  ceiling(x - 1e-9)
}

inv_fmt_num <- function(x, digits = 2) {
  format(round(x, digits), big.mark = ",", nsmall = digits, trim = TRUE)
}

inv_read_table_file <- function(datapath, filename, in_observer = FALSE) {
  fail_fn <- function(msg) {
    if (in_observer) stop(msg, call. = FALSE)
    validate(need(FALSE, msg))
  }
  ext <- tolower(tools::file_ext(filename))
  if (ext == "csv") {
    first_line <- readLines(datapath, n = 1, warn = FALSE)
    sep <- if (length(first_line) > 0 && grepl(";", first_line) && !grepl(",", first_line)) {
      ";"
    } else if (length(first_line) > 0 && grepl("\t", first_line) && !grepl(",", first_line)) {
      "\t"
    } else {
      ","
    }
    df <- utils::read.csv(datapath, sep = sep, stringsAsFactors = FALSE, check.names = FALSE)
    return(as.data.frame(df, stringsAsFactors = FALSE))
  } else if (ext %in% c("xls", "xlsx")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      fail_fn("Package 'readxl' is required to read Excel files. Install it with install.packages('readxl') or upload a CSV file.")
    }
    df <- readxl::read_excel(datapath)
    return(as.data.frame(df, stringsAsFactors = FALSE))
  } else {
    fail_fn("Unsupported file format. Please upload a .csv, .xls, or .xlsx file.")
  }
}

inv_write_xlsx <- function(df, file) {
  if (!requireNamespace("writexl", quietly = TRUE)) {
    stop("Package 'writexl' is required for Excel export. Install it with install.packages('writexl') or use CSV download.")
  }
  writexl::write_xlsx(df, path = file)
}

inv_guess_col <- function(cols, patterns, fallback_idx = 1) {
  norm <- gsub("[^a-z0-9]", "", tolower(cols))
  for (pat in patterns) {
    hits <- which(grepl(pat, norm))
    if (length(hits) > 0) return(cols[hits[1]])
  }
  cols[min(fallback_idx, length(cols))]
}

inv_parse_num_vec <- function(x) {
  if (is.numeric(x)) return(x)
  s <- trimws(as.character(x))
  s[s == ""] <- NA_character_
  s <- gsub("[\\$,\\s]", "", s)
  suppressWarnings(as.numeric(s))
}

inv_split_line <- function(line) {
  parts <- trimws(unlist(strsplit(line, "[,;\t]+")))
  if (length(parts) == 1 && grepl("\\s+", parts[1])) {
    parts <- unlist(strsplit(trimws(parts[1]), "\\s+"))
  }
  parts
}

inv_nonempty_lines <- function(txt) {
  lines <- trimws(unlist(strsplit(txt, "\n")))
  lines[lines != ""]
}

inv_warning_box <- function(msg) {
  tags$div(
    class = "alert alert-warning",
    style = "padding:8px 12px; margin-bottom:10px; font-size:0.9rem;",
    tags$strong("Warning: "), msg
  )
}

inv_summary_box <- function(msg) {
  tags$div(
    style = paste(
      "padding:10px 14px; margin-bottom:12px;",
      "background:#e8f8f5; border-left:4px solid #16a085;",
      "font-weight:bold; font-size:0.98rem; color:#0e6251;"
    ),
    msg
  )
}

inv_calc_eoq_row <- function(item, dem_raw, dem_unit, K, h, c_val, lt_raw, lt_unit, work_days) {
  lam <- inv_rate_to_annual(dem_raw, dem_unit, work_days)
  tau_yr <- inv_duration_to_years(lt_raw, lt_unit, work_days)

  Q_cont <- sqrt(2 * K * lam / h)
  Q_r <- max(1, inv_ceil_safe(Q_cont))
  N_yr <- lam / Q_r
  T_yr <- Q_r / lam
  T_days <- T_yr * work_days
  T_weeks <- T_yr * 52
  T_months <- T_yr * 12

  DL <- lam * tau_yr
  R_pos <- max(0, inv_ceil_safe(DL))
  m_on_way <- floor((DL + 1e-9) / Q_r)
  R_oh <- max(0, inv_ceil_safe(max(0, DL - m_on_way * Q_r)))

  ord_cost <- K * lam / Q_r
  hold_cost <- h * Q_r / 2
  tc_rel <- ord_cost + hold_cost
  tc_cont <- K * lam / Q_cont + h * Q_cont / 2
  purch_cost <- if (!is.na(c_val) && c_val > 0) c_val * lam else NA_real_
  tc_all <- if (!is.na(purch_cost)) tc_rel + purch_cost else NA_real_

  list(
    Item = item,
    Annual_Demand = lam,
    Ordering_Cost_K = K,
    Holding_Cost_h = h,
    Unit_Cost_c = c_val,
    Lead_Time_Years = tau_yr,
    Lead_Time_Input = lt_raw,
    Lead_Time_Unit = lt_unit,
    EOQ_Exact = Q_cont,
    Order_Qty_Q = Q_r,
    Orders_Per_Year = N_yr,
    Cycle_Time_Years = T_yr,
    Cycle_Time_Days = T_days,
    Cycle_Time_Weeks = T_weeks,
    Cycle_Time_Months = T_months,
    Demand_During_LT = DL,
    Orders_On_Way = m_on_way,
    Reorder_Point_Pos = R_pos,
    Reorder_Point_OnHand = R_oh,
    Annual_Ordering_Cost = ord_cost,
    Annual_Holding_Cost = hold_cost,
    Annual_Relevant_Cost = tc_rel,
    Annual_Relevant_Cost_ExactQ = tc_cont,
    Annual_Purchase_Cost = purch_cost,
    Total_Annual_Cost_Incl_Purchase = tc_all
  )
}

inv_calc_epq_row <- function(item, dem_raw, dem_unit, P_raw, P_unit, K, h, c_val, lt_raw, lt_unit, work_days) {
  lam <- inv_rate_to_annual(dem_raw, dem_unit, work_days)
  P_yr <- inv_rate_to_annual(P_raw, P_unit, work_days)
  tau_yr <- inv_duration_to_years(lt_raw, lt_unit, work_days)

  rho <- lam / P_yr
  Q_cont <- sqrt(2 * K * lam / (h * (1 - rho)))
  Q_r <- max(1, inv_ceil_safe(Q_cont))
  I_max <- Q_r * (1 - rho)
  T1_yr <- Q_r / P_yr
  T_yr <- Q_r / lam
  T2_yr <- T_yr - T1_yr
  N_yr <- lam / Q_r

  setup_cost <- K * lam / Q_r
  hold_cost <- h * I_max / 2
  tc_rel <- setup_cost + hold_cost
  tc_cont <- K * lam / Q_cont + h * Q_cont * (1 - rho) / 2
  purch_cost <- if (!is.na(c_val) && c_val > 0) c_val * lam else NA_real_
  tc_all <- if (!is.na(purch_cost)) tc_rel + purch_cost else NA_real_

  if (tau_yr > 0) {
    m_on_way <- floor((tau_yr + 1e-9) / T_yr)
    tau_mod <- max(0, tau_yr - m_on_way * T_yr)
    if (tau_mod <= T2_yr + 1e-12) {
      phase <- "Depletion phase"
      R_oh <- max(0, inv_ceil_safe(lam * tau_mod))
    } else {
      phase <- "Build-up phase"
      t_from_start <- max(0, T_yr - tau_mod)
      R_oh <- max(0, inv_ceil_safe((P_yr - lam) * t_from_start))
    }
  } else {
    m_on_way <- 0
    phase <- "Immediate start (no LT)"
    R_oh <- 0
  }

  list(
    Item = item,
    Annual_Demand = lam,
    Annual_Prod_Rate_P = P_yr,
    Utilization_rho = rho,
    Setup_Cost_K = K,
    Holding_Cost_h = h,
    Unit_Cost_c = c_val,
    Lead_Time_Years = tau_yr,
    EPQ_Exact = Q_cont,
    Lot_Size_Q = Q_r,
    Max_Inventory_Imax = I_max,
    Runs_Per_Year = N_yr,
    Uptime_Years = T1_yr,
    Downtime_Years = T2_yr,
    Cycle_Time_Years = T_yr,
    Uptime_Days = T1_yr * work_days,
    Downtime_Days = T2_yr * work_days,
    Cycle_Time_Days = T_yr * work_days,
    Orders_On_Way = m_on_way,
    Setup_Reorder_Point = R_oh,
    Trigger_Phase = phase,
    Annual_Setup_Cost = setup_cost,
    Annual_Holding_Cost = hold_cost,
    Annual_Relevant_Cost = tc_rel,
    Annual_Relevant_Cost_ExactQ = tc_cont,
    Annual_Production_Cost = purch_cost,
    Total_Annual_Cost_Incl_Prod = tc_all
  )
}

# ==============================================================================
# SUB-MODULE 1: ABC ANALYSIS
# ==============================================================================
inv_abc_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("ABC Analysis Inputs"),
      helpText("Upload an Excel (.xlsx / .xls) or CSV file containing item code, annual demand, and unit cost."),
      fileInput(
        ns("abc_file"), "Upload Item List (CSV or Excel):",
        accept = c(".csv", ".xls", ".xlsx")
      ),
      uiOutput(ns("abc_col_map_ui")),
      hr(),
      h5("Class Thresholds (% of Annual $ Volume)"),
      numericInput(ns("abc_lim_a"), "Class A Upper Limit (%):", value = 80, min = 1, max = 98, step = 1),
      numericInput(ns("abc_lim_b"), "Class B Upper Limit (%):", value = 95, min = 2, max = 99, step = 1),
      helpText("Items above the Class B limit are assigned to Class C."),
      hr(),
      numericInput(ns("abc_top_n"), "Max Items Shown in Pareto Chart (0 = all):", value = 0, min = 0, step = 5),
      downloadButton(ns("abc_dl_xlsx"), "Download Excel (.xlsx)"),
      downloadButton(ns("abc_dl_csv"), "Download CSV (.csv)")
    ),
    mainPanel(
      h4("ABC Classification Results"),
      uiOutput(ns("abc_warning_ui")),
      uiOutput(ns("abc_summary_ui")),
      fluidRow(
        column(12, h5("Class Summary"), tableOutput(ns("abc_class_table")))
      ),
      plotOutput(ns("abc_pareto_plot"), height = "380px"),
      hr(),
      h5("Item-Level ABC Table"),
      div(style = "overflow-x:auto;", tableOutput(ns("abc_table")))
    )
  )
}

inv_abc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    raw_df <- reactive({
      req(input$abc_file)
      df <- inv_read_table_file(input$abc_file$datapath, input$abc_file$name)
      validate(need(nrow(df) >= 1 && ncol(df) >= 3, "Uploaded file must have at least 1 row and 3 columns (Item Code, Annual Demand, Unit Cost)."))
      df
    })

    output$abc_col_map_ui <- renderUI({
      df <- raw_df()
      cols <- names(df)
      tagList(
        selectInput(ns("abc_col_code"), "Item Code Column:", choices = cols,
                    selected = inv_guess_col(cols, c("item", "code", "sku", "part", "name", "id"), 1)),
        selectInput(ns("abc_col_dem"), "Annual Demand Column:", choices = cols,
                    selected = inv_guess_col(cols, c("demand", "qty", "quantity", "usage", "vol", "units"), 2)),
        selectInput(ns("abc_col_cost"), "Unit Cost Column:", choices = cols,
                    selected = inv_guess_col(cols, c("cost", "price", "unitcost", "value"), 3))
      )
    })

    abc_res <- reactive({
      validate(need(!is.null(input$abc_file), "Upload a CSV or Excel file with item code, annual demand, and unit cost to run ABC analysis."))
      df <- raw_df()
      req(input$abc_col_code, input$abc_col_dem, input$abc_col_cost)

      lim_a <- input$abc_lim_a
      lim_b <- input$abc_lim_b
      validate(need(
        !is.na(lim_a) && !is.na(lim_b) && lim_a > 0 && lim_b < 100 && lim_a < lim_b,
        "Class thresholds must satisfy 0 < Class A Limit < Class B Limit < 100."
      ))

      codes <- trimws(as.character(df[[input$abc_col_code]]))
      dem <- inv_parse_num_vec(df[[input$abc_col_dem]])
      cost <- inv_parse_num_vec(df[[input$abc_col_cost]])

      bad_code <- is.na(codes) | codes == ""
      bad_num <- is.na(dem) | is.na(cost)
      neg_val <- (!is.na(dem) & dem < 0) | (!is.na(cost) & cost < 0)

      validate(need(!all(bad_code | bad_num | neg_val), "No valid rows found. Check for missing or negative demand/unit cost values."))

      warn_msgs <- character(0)
      if (any(bad_code | bad_num)) {
        warn_msgs <- c(warn_msgs, sprintf("%d row(s) had missing or non-numeric values and were excluded.", sum(bad_code | bad_num)))
      }
      if (any(neg_val)) {
        warn_msgs <- c(warn_msgs, sprintf("%d row(s) had negative demand or unit cost and were excluded.", sum(neg_val)))
      }

      keep <- !(bad_code | bad_num | neg_val)
      work <- data.frame(
        Item_Code = codes[keep],
        Annual_Demand = dem[keep],
        Unit_Cost = cost[keep],
        stringsAsFactors = FALSE
      )
      work$Annual_Dollar_Volume <- work$Annual_Demand * work$Unit_Cost
      tot_vol <- sum(work$Annual_Dollar_Volume)
      validate(need(tot_vol > 0, "Total annual dollar volume must be greater than 0."))

      work <- work[order(-work$Annual_Dollar_Volume, work$Item_Code), , drop = FALSE]
      rownames(work) <- NULL
      work$Rank <- seq_len(nrow(work))
      work$Pct_of_Dollar_Volume <- 100 * work$Annual_Dollar_Volume / tot_vol
      work$Cumulative_Dollar_Volume <- cumsum(work$Annual_Dollar_Volume)
      work$Cumulative_Pct <- 100 * work$Cumulative_Dollar_Volume / tot_vol
      prev_cum <- c(0, head(work$Cumulative_Pct, -1))
      work$Class <- ifelse(
        prev_cum < lim_a - 1e-9, "A",
        ifelse(prev_cum < lim_b - 1e-9, "B", "C")
      )

      work <- work[, c(
        "Rank", "Item_Code", "Annual_Demand", "Unit_Cost",
        "Annual_Dollar_Volume", "Pct_of_Dollar_Volume",
        "Cumulative_Dollar_Volume", "Cumulative_Pct", "Class"
      )]

      n_tot <- nrow(work)
      class_rows <- lapply(c("A", "B", "C"), function(cl) {
        sub <- work[work$Class == cl, , drop = FALSE]
        data.frame(
          Class = cl,
          Item_Count = nrow(sub),
          Pct_of_Items = round(100 * nrow(sub) / n_tot, 2),
          Annual_Dollar_Volume = round(sum(sub$Annual_Dollar_Volume), 2),
          Pct_of_Dollar_Volume = round(100 * sum(sub$Annual_Dollar_Volume) / tot_vol, 2),
          stringsAsFactors = FALSE
        )
      })
      cls_df <- do.call(rbind, class_rows)
      cls_df <- rbind(cls_df, data.frame(
        Class = "TOTAL",
        Item_Count = n_tot,
        Pct_of_Items = 100,
        Annual_Dollar_Volume = round(tot_vol, 2),
        Pct_of_Dollar_Volume = 100,
        stringsAsFactors = FALSE
      ))

      list(table = work, summary = cls_df, lim_a = lim_a, lim_b = lim_b, tot_vol = tot_vol, warnings = warn_msgs)
    })

    output$abc_warning_ui <- renderUI({
      msgs <- abc_res()$warnings
      if (length(msgs) > 0) inv_warning_box(paste(msgs, collapse = " "))
    })

    output$abc_summary_ui <- renderUI({
      s <- abc_res()$summary
      a <- s[s$Class == "A", ]; b <- s[s$Class == "B", ]; cc <- s[s$Class == "C", ]
      inv_summary_box(sprintf(
        "Classify %d item(s) as A (%.1f%% of $ volume), %d as B (%.1f%%), and %d as C (%.1f%%); prioritize tight inventory control and frequent review for Class A items.",
        a$Item_Count, a$Pct_of_Dollar_Volume, b$Item_Count, b$Pct_of_Dollar_Volume, cc$Item_Count, cc$Pct_of_Dollar_Volume
      ))
    })

    output$abc_class_table <- renderTable({ abc_res()$summary }, digits = 2, rownames = FALSE)
    output$abc_table <- renderTable({
      df <- abc_res()$table
      colnames(df) <- c(
        "Rank", "Item Code", "Annual Demand", "Unit Cost ($)",
        "Annual $ Volume", "% of $ Volume", "Cum. $ Volume", "Cum. %", "Class"
      )
      df
    }, digits = 2, rownames = FALSE)

    output$abc_pareto_plot <- renderPlot({
      r <- abc_res()
      df <- r$table
      top_n <- suppressWarnings(as.integer(input$abc_top_n))
      if (!is.na(top_n) && top_n > 0 && top_n < nrow(df)) {
        df <- head(df, top_n)
        plot_title <- sprintf("ABC Pareto Chart (Top %d of %d Items)", top_n, nrow(r$table))
      } else {
        plot_title <- sprintf("ABC Pareto Chart (%d Items)", nrow(r$table))
      }
      df$Item_Label <- factor(df$Item_Code, levels = df$Item_Code)
      max_bar <- max(df$Annual_Dollar_Volume)
      scale_f <- max_bar / 100
      df$Cum_Scaled <- df$Cumulative_Pct * scale_f

      lim_df <- data.frame(
        y = c(r$lim_a * scale_f, r$lim_b * scale_f),
        lbl = c(sprintf("A limit (%g%%)", r$lim_a), sprintf("B limit (%g%%)", r$lim_b))
      )

      p <- ggplot(df, aes(x = Item_Label)) +
        geom_col(aes(y = Annual_Dollar_Volume, fill = Class), width = 0.72, alpha = 0.88)
      if (nrow(df) > 1) {
        p <- p + geom_line(aes(y = Cum_Scaled, group = 1), color = "#2c3e50", linewidth = 1.0)
      }
      p +
        geom_point(aes(y = Cum_Scaled), color = "#2c3e50", size = 2.0) +
        geom_hline(data = lim_df, aes(yintercept = y), linetype = "dashed", color = "#7f8c8d", linewidth = 0.7) +
        annotate("text", x = nrow(df) + 0.42, y = lim_df$y[1], label = lim_df$lbl[1],
                 hjust = 1, vjust = -0.45, color = "#5d6d7e", size = 3.0, fontface = "bold") +
        annotate("text", x = nrow(df) + 0.42, y = lim_df$y[2], label = lim_df$lbl[2],
                 hjust = 1, vjust = -0.45, color = "#5d6d7e", size = 3.0, fontface = "bold") +
        scale_fill_manual(values = c("A" = "#e74c3c", "B" = "#f39c12", "C" = "#3498db")) +
        scale_y_continuous(
          name = "Annual $ Volume",
          sec.axis = sec_axis(~ . / scale_f, name = "Cumulative % of $ Volume", breaks = seq(0, 100, by = 20))
        ) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = if (nrow(df) > 10) 45 else 0, hjust = if (nrow(df) > 10) 1 else 0.5),
          legend.position = "top"
        ) +
        labs(title = plot_title, x = "Item Code (Sorted Descending by Annual $ Volume)", fill = "Class")
    })

    output$abc_dl_csv <- downloadHandler(
      filename = function() paste0("abc_analysis_", Sys.Date(), ".csv"),
      content = function(file) {
        utils::write.csv(abc_res()$table, file, row.names = FALSE)
      }
    )

    output$abc_dl_xlsx <- downloadHandler(
      filename = function() paste0("abc_analysis_", Sys.Date(), ".xlsx"),
      content = function(file) {
        inv_write_xlsx(abc_res()$table, file)
      }
    )
  })
}

# ==============================================================================
# SUB-MODULE 2: EOQ & REORDER POINT
# ==============================================================================
inv_eoq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("EOQ & Reorder Point Inputs"),
      radioButtons(
        ns("eoq_mode"), "Data Input Mode:",
        choices = c("Manual Input (Single Item)" = "manual", "Upload File (Excel / CSV)" = "file"),
        inline = TRUE
      ),
      fluidRow(
        column(6, selectInput(ns("eoq_dem_unit"), "Demand Time Unit:", choices = inv_time_units, selected = "year")),
        column(6, selectInput(ns("eoq_lt_unit"), "Lead Time Unit:", choices = inv_time_units, selected = "day"))
      ),
      numericInput(ns("eoq_work_days"), "Working Days per Year:", value = 250, min = 1, max = 366, step = 1),
      radioButtons(
        ns("eoq_h_mode"), "Holding Cost Entry:",
        choices = c("Direct h ($/unit/year)" = "direct", "Interest rate I (%) x Unit cost c" = "rate"),
        inline = FALSE
      ),
      hr(),
      conditionalPanel(
        condition = "input.eoq_mode == 'manual'",
        ns = ns,
        textInput(ns("eoq_item"), "Item Code / Name (optional):", value = "", placeholder = "e.g., SKU-101"),
        numericInput(ns("eoq_dem"), "Demand (per selected unit):", value = NA, min = 0),
        numericInput(ns("eoq_K"), "Ordering / Setup Cost K ($/order):", value = NA, min = 0),
        conditionalPanel(
          condition = "input.eoq_h_mode == 'direct'",
          ns = ns,
          numericInput(ns("eoq_h"), "Annual Holding Cost h ($/unit/year):", value = NA, min = 0),
          numericInput(ns("eoq_c_opt"), "Unit Cost c (optional, $):", value = NA, min = 0)
        ),
        conditionalPanel(
          condition = "input.eoq_h_mode == 'rate'",
          ns = ns,
          numericInput(ns("eoq_I"), "Annual Interest / Carrying Rate I (%):", value = NA, min = 0),
          numericInput(ns("eoq_c_req"), "Unit Cost c ($):", value = NA, min = 0)
        ),
        numericInput(ns("eoq_lt"), "Lead Time (in selected unit):", value = NA, min = 0)
      ),
      conditionalPanel(
        condition = "input.eoq_mode == 'file'",
        ns = ns,
        fileInput(ns("eoq_file"), "Upload Item Data (CSV / Excel):", accept = c(".csv", ".xls", ".xlsx")),
        uiOutput(ns("eoq_col_map_ui")),
        uiOutput(ns("eoq_item_pick_ui"))
      ),
      hr(),
      helpText("Time conversion: 1 year = 12 months = 52 weeks = Working Days/Year. Order quantities and reorder points are rounded up to whole units."),
      downloadButton(ns("eoq_dl_xlsx"), "Download Policy (.xlsx)"),
      downloadButton(ns("eoq_dl_csv"), "Download Policy (.csv)")
    ),
    mainPanel(
      h4("EOQ & Reorder Point Policy"),
      uiOutput(ns("eoq_warning_ui")),
      uiOutput(ns("eoq_summary_ui")),
      tableOutput(ns("eoq_result_table")),
      plotOutput(ns("eoq_plot"), height = "370px"),
      conditionalPanel(
        condition = "input.eoq_mode == 'file'",
        ns = ns,
        hr(),
        h5("Batch Policy Table (All Uploaded Items)"),
        div(style = "overflow-x:auto;", tableOutput(ns("eoq_batch_table")))
      )
    )
  )
}

inv_eoq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    eoq_file_df <- reactive({
      req(input$eoq_file)
      df <- inv_read_table_file(input$eoq_file$datapath, input$eoq_file$name)
      validate(need(nrow(df) >= 1, "Uploaded file has no data rows."))
      df
    })

    output$eoq_col_map_ui <- renderUI({
      df <- eoq_file_df()
      cols <- names(df)
      tagList(
        selectInput(ns("eoq_col_item"), "Item Code Column:", choices = cols,
                    selected = inv_guess_col(cols, c("item", "code", "sku", "part", "name", "id"), 1)),
        selectInput(ns("eoq_col_dem"), "Demand Column:", choices = cols,
                    selected = inv_guess_col(cols, c("demand", "lambda", "qty", "usage"), 2)),
        selectInput(ns("eoq_col_K"), "Ordering Cost (K) Column:", choices = cols,
                    selected = inv_guess_col(cols, c("order", "setup", "^k$", "fixed"), 3)),
        if (input$eoq_h_mode == "direct") {
          tagList(
            selectInput(ns("eoq_col_h"), "Holding Cost (h) Column:", choices = cols,
                        selected = inv_guess_col(cols, c("hold", "carry", "^h$"), 4)),
            selectInput(ns("eoq_col_c_opt"), "Unit Cost (c) Column (optional):",
                        choices = c("(None)" = "", cols), selected = "")
          )
        } else {
          tagList(
            selectInput(ns("eoq_col_I"), "Interest Rate I (%) Column:", choices = cols,
                        selected = inv_guess_col(cols, c("rate", "interest", "^i$", "pct", "percent"), 4)),
            selectInput(ns("eoq_col_c_req"), "Unit Cost (c) Column:", choices = cols,
                        selected = inv_guess_col(cols, c("cost", "price", "unitcost", "^c$"), 5))
          )
        },
        selectInput(ns("eoq_col_lt"), "Lead Time Column:", choices = cols,
                    selected = inv_guess_col(cols, c("lead", "tau", "lt", "days", "weeks"), ncol(df)))
      )
    })

    eoq_data <- reactive({
      wd <- input$eoq_work_days
      validate(need(!is.na(wd) && wd > 0, "Working days per year must be a positive number."))

      if (input$eoq_mode == "manual") {
        dem <- input$eoq_dem
        K <- input$eoq_K
        lt <- input$eoq_lt
        item_lbl <- if (nzchar(trimws(input$eoq_item))) trimws(input$eoq_item) else "Item 1"

        validate(need(!is.na(dem) && !is.na(K) && !is.na(lt), "Enter demand, ordering cost K, holding cost inputs, and lead time."))
        validate(need(dem > 0, "Demand must be greater than 0."))
        validate(need(K >= 0, "Ordering cost K cannot be negative."))
        validate(need(lt >= 0, "Lead time cannot be negative."))

        if (input$eoq_h_mode == "direct") {
          h <- input$eoq_h
          c_val <- if (!is.null(input$eoq_c_opt)) input$eoq_c_opt else NA_real_
          validate(need(!is.na(h), "Enter annual holding cost h."))
          validate(need(h > 0, "Holding cost h must be greater than 0."))
          validate(need(is.na(c_val) || c_val >= 0, "Unit cost c cannot be negative."))
        } else {
          I_pct <- input$eoq_I
          c_val <- input$eoq_c_req
          validate(need(!is.na(I_pct) && !is.na(c_val), "Enter annual interest rate I (%) and unit cost c."))
          validate(need(I_pct > 0, "Interest rate I (%) must be greater than 0."))
          validate(need(c_val > 0, "Unit cost c must be greater than 0."))
          h <- (I_pct / 100) * c_val
        }

        res_list <- list(inv_calc_eoq_row(item_lbl, dem, input$eoq_dem_unit, K, h, c_val, lt, input$eoq_lt_unit, wd))
        return(list(rows = res_list, warnings = character(0)))
      } else {
        validate(need(!is.null(input$eoq_file), "Upload a CSV or Excel file to evaluate EOQ policies."))
        df <- eoq_file_df()
        req(input$eoq_col_item, input$eoq_col_dem, input$eoq_col_K, input$eoq_col_lt)

        items <- trimws(as.character(df[[input$eoq_col_item]]))
        dems <- inv_parse_num_vec(df[[input$eoq_col_dem]])
        Ks <- inv_parse_num_vec(df[[input$eoq_col_K]])
        lts <- inv_parse_num_vec(df[[input$eoq_col_lt]])

        if (input$eoq_h_mode == "direct") {
          req(input$eoq_col_h)
          hs <- inv_parse_num_vec(df[[input$eoq_col_h]])
          cs <- if (!is.null(input$eoq_col_c_opt) && nzchar(input$eoq_col_c_opt)) {
            inv_parse_num_vec(df[[input$eoq_col_c_opt]])
          } else {
            rep(NA_real_, nrow(df))
          }
        } else {
          req(input$eoq_col_I, input$eoq_col_c_req)
          Is <- inv_parse_num_vec(df[[input$eoq_col_I]])
          cs <- inv_parse_num_vec(df[[input$eoq_col_c_req]])
          hs <- (Is / 100) * cs
        }

        res_list <- list()
        warns <- character(0)
        skipped <- 0
        for (i in seq_len(nrow(df))) {
          if (is.na(items[i]) || items[i] == "" || is.na(dems[i]) || is.na(Ks[i]) || is.na(hs[i]) || is.na(lts[i]) ||
              dems[i] <= 0 || Ks[i] < 0 || hs[i] <= 0 || lts[i] < 0 || (!is.na(cs[i]) && cs[i] < 0)) {
            skipped <- skipped + 1
          } else {
            res_list[[length(res_list) + 1]] <- inv_calc_eoq_row(
              items[i], dems[i], input$eoq_dem_unit, Ks[i], hs[i], cs[i], lts[i], input$eoq_lt_unit, wd
            )
          }
        }
        validate(need(length(res_list) >= 1, "No valid rows found in the uploaded file. Check for missing, negative, or zero demand/holding cost."))
        if (skipped > 0) warns <- c(warns, sprintf("%d row(s) with missing, negative, or invalid values were skipped.", skipped))
        return(list(rows = res_list, warnings = warns))
      }
    })

    output$eoq_item_pick_ui <- renderUI({
      rows <- eoq_data()$rows
      nms <- sapply(rows, function(x) x$Item)
      selectInput(ns("eoq_sel_idx"), "Inspect Item:", choices = stats::setNames(seq_along(nms), nms), selected = 1)
    })

    active_eoq <- reactive({
      rows <- eoq_data()$rows
      idx <- if (input$eoq_mode == "file") suppressWarnings(as.integer(input$eoq_sel_idx)) else 1L
      if (is.na(idx) || idx < 1 || idx > length(rows)) idx <- 1L
      rows[[idx]]
    })

    eoq_policy_df <- reactive({
      rows <- eoq_data()$rows
      do.call(rbind, lapply(rows, function(r) {
        data.frame(
          Item = r$Item,
          Annual_Demand = round(r$Annual_Demand, 2),
          Holding_Cost_h = round(r$Holding_Cost_h, 4),
          EOQ_Exact = round(r$EOQ_Exact, 2),
          Order_Qty_Rounded = r$Order_Qty_Q,
          Orders_Per_Year = round(r$Orders_Per_Year, 2),
          Cycle_Time_Days = round(r$Cycle_Time_Days, 2),
          Cycle_Time_Weeks = round(r$Cycle_Time_Weeks, 2),
          Demand_During_LT = round(r$Demand_During_LT, 2),
          Orders_On_Way = r$Orders_On_Way,
          Reorder_Point_InvPos = r$Reorder_Point_Pos,
          Reorder_Point_OnHand = r$Reorder_Point_OnHand,
          Annual_Ordering_Cost = round(r$Annual_Ordering_Cost, 2),
          Annual_Holding_Cost = round(r$Annual_Holding_Cost, 2),
          Annual_Relevant_Cost = round(r$Annual_Relevant_Cost, 2),
          Annual_Purchase_Cost = if (!is.na(r$Annual_Purchase_Cost)) round(r$Annual_Purchase_Cost, 2) else NA_real_,
          Total_Cost_Incl_Purchase = if (!is.na(r$Total_Annual_Cost_Incl_Purchase)) round(r$Total_Annual_Cost_Incl_Purchase, 2) else NA_real_,
          stringsAsFactors = FALSE
        )
      }))
    })

    output$eoq_warning_ui <- renderUI({
      msgs <- eoq_data()$warnings
      r <- active_eoq()
      if (r$Orders_On_Way >= 1) {
        msgs <- c(msgs, sprintf(
          "Lead time (%.2f %s) exceeds or equals cycle time (%.2f %s). When placing a new order, %d order(s) are already on the way (Inventory Position R = %d; On-Hand trigger R = %d).",
          r$Lead_Time_Input, inv_unit_label(r$Lead_Time_Unit),
          inv_years_to_unit(r$Cycle_Time_Years, r$Lead_Time_Unit, input$eoq_work_days),
          inv_unit_label(r$Lead_Time_Unit), r$Orders_On_Way, r$Reorder_Point_Pos, r$Reorder_Point_OnHand
        ))
      }
      if (length(msgs) > 0) inv_warning_box(paste(msgs, collapse = " "))
    })

    output$eoq_summary_ui <- renderUI({
      r <- active_eoq()
      cyc_disp <- sprintf("%.1f weeks", r$Cycle_Time_Weeks)
      lt_part <- if (r$Orders_On_Way >= 1) {
        sprintf("when on-hand stock falls to %d units (inventory position %d units; %d order(s) already on the way)",
                r$Reorder_Point_OnHand, r$Reorder_Point_Pos, r$Orders_On_Way)
      } else {
        sprintf("when stock falls to %d units", r$Reorder_Point_OnHand)
      }
      inv_summary_box(sprintf(
        "Order %d units %s; this happens about every %s, costing $%s/year (ordering + holding).",
        r$Order_Qty_Q, lt_part, cyc_disp, inv_fmt_num(r$Annual_Relevant_Cost)
      ))
    })

    output$eoq_result_table <- renderTable({
      r <- active_eoq()
      metrics <- c(
        "Item",
        "Annual Demand (units/year)",
        "Holding Cost h ($/unit/year)",
        "Exact EOQ (unrounded)",
        "Order Quantity Q* (rounded up)",
        "Orders per Year (N)",
        "Time Between Orders (T)",
        "Demand During Lead Time (lambda * tau)",
        "Orders Already on the Way (floor(tau/T))",
        "Reorder Point — Inventory Position (rounded up)",
        "Reorder Point — On-Hand Stock (rounded up)",
        "Annual Ordering Cost (rounded Q*)",
        "Annual Holding Cost (rounded Q*)",
        "Annual Relevant Cost: Ord + Hold (rounded Q*)",
        "Annual Relevant Cost (unrounded Q*)"
      )
      vals <- c(
        r$Item,
        inv_fmt_num(r$Annual_Demand, 2),
        inv_fmt_num(r$Holding_Cost_h, 4),
        inv_fmt_num(r$EOQ_Exact, 2),
        as.character(r$Order_Qty_Q),
        inv_fmt_num(r$Orders_Per_Year, 2),
        sprintf("%.2f days | %.2f weeks | %.2f months | %.4f years",
                r$Cycle_Time_Days, r$Cycle_Time_Weeks, r$Cycle_Time_Months, r$Cycle_Time_Years),
        inv_fmt_num(r$Demand_During_LT, 2),
        as.character(r$Orders_On_Way),
        as.character(r$Reorder_Point_Pos),
        as.character(r$Reorder_Point_OnHand),
        paste0("$", inv_fmt_num(r$Annual_Ordering_Cost, 2)),
        paste0("$", inv_fmt_num(r$Annual_Holding_Cost, 2)),
        paste0("$", inv_fmt_num(r$Annual_Relevant_Cost, 2)),
        paste0("$", inv_fmt_num(r$Annual_Relevant_Cost_ExactQ, 2))
      )
      if (!is.na(r$Annual_Purchase_Cost)) {
        metrics <- c(metrics, "Annual Purchase Cost (c * lambda)", "Total Annual Cost incl. Purchase")
        vals <- c(vals, paste0("$", inv_fmt_num(r$Annual_Purchase_Cost, 2)),
                  paste0("$", inv_fmt_num(r$Total_Annual_Cost_Incl_Purchase, 2)))
      }
      data.frame(Metric = metrics, Value = vals, stringsAsFactors = FALSE)
    }, rownames = FALSE)

    output$eoq_plot <- renderPlot({
      r <- active_eoq()
      wd <- input$eoq_work_days
      disp_u <- input$eoq_lt_unit
      T_u <- inv_years_to_unit(r$Cycle_Time_Years, disp_u, wd)
      tau_u <- inv_years_to_unit(r$Lead_Time_Years, disp_u, wd)
      Q <- r$Order_Qty_Q
      m <- r$Orders_On_Way
      R_oh <- r$Reorder_Point_OnHand
      R_pos <- r$Reorder_Point_Pos

      n_cycles <- max(3L, as.integer(ceiling(tau_u / T_u)) + 2L)
      n_cycles <- min(n_cycles, 8L)

      # Sawtooth on-hand inventory
      oh_t <- numeric(0); oh_y <- numeric(0)
      for (k in 0:(n_cycles - 1)) {
        oh_t <- c(oh_t, k * T_u, (k + 1) * T_u, (k + 1) * T_u)
        oh_y <- c(oh_y, Q, 0, Q)
      }
      oh_df <- data.frame(Time = oh_t, Inventory = oh_y, Series = "On-Hand Inventory")

      # Trigger time inside cycle: t_rem = tau_u mod T_u
      rem_u <- tau_u - m * T_u
      t_trig_in_cycle <- max(0, T_u - rem_u)

      p <- ggplot(oh_df, aes(x = Time, y = Inventory, color = Series)) +
        geom_line(linewidth = 1.1)

      # If tau >= T, also plot Inventory Position (On-Hand + On-Order)
      if (m >= 1) {
        ip_t <- numeric(0); ip_y <- numeric(0)
        for (k in 0:(n_cycles - 1)) {
          t0 <- k * T_u
          t1 <- t0 + t_trig_in_cycle
          t2 <- (k + 1) * T_u
          if (t_trig_in_cycle > 1e-9 && t_trig_in_cycle < T_u - 1e-9) {
            ip_t <- c(ip_t, t0, t1, t1, t2)
            ip_y <- c(ip_y, Q * (m + 1), R_pos, R_pos + Q, Q * (m + 1))
          } else {
            ip_t <- c(ip_t, t0, t2, t2)
            ip_y <- c(ip_y, R_pos + Q, R_pos, R_pos + Q)
          }
        }
        ip_df <- data.frame(Time = ip_t, Inventory = ip_y, Series = "Inventory Position (On-Hand + On-Order)")
        p <- p +
          geom_line(data = ip_df, linewidth = 0.9, linetype = "longdash") +
          geom_hline(yintercept = R_pos, linetype = "dotted", color = "#8e44ad", linewidth = 0.8) +
          annotate("text", x = n_cycles * T_u, y = R_pos,
                   label = sprintf("R (Inv. Pos.) = %d", R_pos),
                   hjust = 1.02, vjust = -0.5, color = "#8e44ad", size = 3.2, fontface = "bold")
      }

      if (tau_u > 0) {
        t_arr <- n_cycles * T_u
        t_ord <- t_arr - tau_u
        p <- p +
          geom_hline(yintercept = R_oh, linetype = "dashed", color = "#c0392b", linewidth = 0.85) +
          annotate("text", x = 0, y = R_oh,
                   label = sprintf("R (On-Hand) = %d", R_oh),
                   hjust = -0.05, vjust = -0.5, color = "#c0392b", size = 3.3, fontface = "bold")
        if (t_ord >= 0) {
          p <- p +
            geom_point(data = data.frame(x = t_ord, y = R_oh), aes(x = x, y = y),
                       color = "#c0392b", size = 3.5, inherit.aes = FALSE) +
            annotate("segment", x = t_ord, xend = t_arr, y = Q * 0.08, yend = Q * 0.08,
                     arrow = ggplot2::arrow(ends = "both", length = grid::unit(0.18, "cm")),
                     color = "#2c3e50", linewidth = 0.7) +
            annotate("text", x = (t_ord + t_arr) / 2, y = Q * 0.08,
                     label = sprintf("Lead Time = %.2f %s", tau_u, inv_unit_label(disp_u)),
                     vjust = -0.6, size = 3.1, color = "#2c3e50", fontface = "bold")
        }
      }

      p +
        scale_color_manual(values = c(
          "On-Hand Inventory" = "#16a085",
          "Inventory Position (On-Hand + On-Order)" = "#8e44ad"
        )) +
        theme_minimal() +
        theme(legend.position = "top") +
        labs(
          title = sprintf("EOQ Inventory Level Over Time — %s (Q* = %d, T = %.2f %s)",
                          r$Item, Q, T_u, inv_unit_label(disp_u)),
          x = sprintf("Time (%s)", inv_unit_label(disp_u)),
          y = "Inventory (Units)",
          color = ""
        )
    })

    output$eoq_batch_table <- renderTable({ eoq_policy_df() }, digits = 2, na = "", rownames = FALSE)

    output$eoq_dl_csv <- downloadHandler(
      filename = function() paste0("eoq_policy_", Sys.Date(), ".csv"),
      content = function(file) utils::write.csv(eoq_policy_df(), file, row.names = FALSE)
    )
    output$eoq_dl_xlsx <- downloadHandler(
      filename = function() paste0("eoq_policy_", Sys.Date(), ".xlsx"),
      content = function(file) inv_write_xlsx(eoq_policy_df(), file)
    )
  })
}

# ==============================================================================
# SUB-MODULE 3: PRODUCTION LOT SIZE (EPQ)
# ==============================================================================
inv_epq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("EPQ (Production Lot Size) Inputs"),
      radioButtons(
        ns("epq_mode"), "Data Input Mode:",
        choices = c("Manual Input (Single Item)" = "manual", "Upload File (Excel / CSV)" = "file"),
        inline = TRUE
      ),
      fluidRow(
        column(6, selectInput(ns("epq_dem_unit"), "Demand Unit:", choices = inv_time_units, selected = "year")),
        column(6, selectInput(ns("epq_P_unit"), "Prod. Rate (P) Unit:", choices = inv_time_units, selected = "year"))
      ),
      fluidRow(
        column(6, selectInput(ns("epq_lt_unit"), "Lead Time Unit:", choices = inv_time_units, selected = "day")),
        column(6, numericInput(ns("epq_work_days"), "Working Days/Yr:", value = 250, min = 1, max = 366, step = 1))
      ),
      radioButtons(
        ns("epq_h_mode"), "Holding Cost Entry:",
        choices = c("Direct h ($/unit/year)" = "direct", "Interest rate I (%) x Unit cost c" = "rate"),
        inline = FALSE
      ),
      hr(),
      conditionalPanel(
        condition = "input.epq_mode == 'manual'",
        ns = ns,
        textInput(ns("epq_item"), "Item Code / Name (optional):", value = "", placeholder = "e.g., PART-204"),
        numericInput(ns("epq_dem"), "Demand Rate lambda (per Demand Unit):", value = NA, min = 0),
        numericInput(ns("epq_P"), "Production Rate P (per P Unit):", value = NA, min = 0),
        numericInput(ns("epq_K"), "Setup Cost K ($/run):", value = NA, min = 0),
        conditionalPanel(
          condition = "input.epq_h_mode == 'direct'",
          ns = ns,
          numericInput(ns("epq_h"), "Annual Holding Cost h ($/unit/year):", value = NA, min = 0),
          numericInput(ns("epq_c_opt"), "Unit Cost c (optional, $):", value = NA, min = 0)
        ),
        conditionalPanel(
          condition = "input.epq_h_mode == 'rate'",
          ns = ns,
          numericInput(ns("epq_I"), "Annual Interest Rate I (%):", value = NA, min = 0),
          numericInput(ns("epq_c_req"), "Unit Cost c ($):", value = NA, min = 0)
        ),
        numericInput(ns("epq_lt"), "Setup Lead Time (optional, 0 if none):", value = 0, min = 0)
      ),
      conditionalPanel(
        condition = "input.epq_mode == 'file'",
        ns = ns,
        fileInput(ns("epq_file"), "Upload Item Data (CSV / Excel):", accept = c(".csv", ".xls", ".xlsx")),
        uiOutput(ns("epq_col_map_ui")),
        uiOutput(ns("epq_item_pick_ui"))
      ),
      hr(),
      downloadButton(ns("epq_dl_xlsx"), "Download Policy (.xlsx)"),
      downloadButton(ns("epq_dl_csv"), "Download Policy (.csv)")
    ),
    mainPanel(
      h4("EPQ Production Policy"),
      uiOutput(ns("epq_warning_ui")),
      uiOutput(ns("epq_summary_ui")),
      tableOutput(ns("epq_result_table")),
      plotOutput(ns("epq_plot"), height = "370px"),
      conditionalPanel(
        condition = "input.epq_mode == 'file'",
        ns = ns,
        hr(),
        h5("Batch EPQ Policy Table (All Uploaded Items)"),
        div(style = "overflow-x:auto;", tableOutput(ns("epq_batch_table")))
      )
    )
  )
}

inv_epq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    epq_file_df <- reactive({
      req(input$epq_file)
      df <- inv_read_table_file(input$epq_file$datapath, input$epq_file$name)
      validate(need(nrow(df) >= 1, "Uploaded file has no data rows."))
      df
    })

    output$epq_col_map_ui <- renderUI({
      df <- epq_file_df()
      cols <- names(df)
      tagList(
        selectInput(ns("epq_col_item"), "Item Code Column:", choices = cols,
                    selected = inv_guess_col(cols, c("item", "code", "sku", "part", "name", "id"), 1)),
        selectInput(ns("epq_col_dem"), "Demand Rate Column:", choices = cols,
                    selected = inv_guess_col(cols, c("demand", "lambda", "usage"), 2)),
        selectInput(ns("epq_col_P"), "Production Rate (P) Column:", choices = cols,
                    selected = inv_guess_col(cols, c("prod", "^p$", "capacity", "output", "rate"), 3)),
        selectInput(ns("epq_col_K"), "Setup Cost (K) Column:", choices = cols,
                    selected = inv_guess_col(cols, c("setup", "order", "^k$"), 4)),
        if (input$epq_h_mode == "direct") {
          tagList(
            selectInput(ns("epq_col_h"), "Holding Cost (h) Column:", choices = cols,
                        selected = inv_guess_col(cols, c("hold", "carry", "^h$"), 5)),
            selectInput(ns("epq_col_c_opt"), "Unit Cost (c) Column (optional):",
                        choices = c("(None)" = "", cols), selected = "")
          )
        } else {
          tagList(
            selectInput(ns("epq_col_I"), "Interest Rate I (%) Column:", choices = cols,
                        selected = inv_guess_col(cols, c("rate", "interest", "^i$", "pct"), 5)),
            selectInput(ns("epq_col_c_req"), "Unit Cost (c) Column:", choices = cols,
                        selected = inv_guess_col(cols, c("cost", "price", "unitcost", "^c$"), 6))
          )
        },
        selectInput(ns("epq_col_lt"), "Lead Time Column (optional):",
                    choices = c("(Assume 0)" = "", cols), selected = "")
      )
    })

    epq_data <- reactive({
      wd <- input$epq_work_days
      validate(need(!is.na(wd) && wd > 0, "Working days per year must be positive."))

      if (input$epq_mode == "manual") {
        dem <- input$epq_dem
        P_val <- input$epq_P
        K <- input$epq_K
        lt <- if (!is.na(input$epq_lt)) input$epq_lt else 0
        item_lbl <- if (nzchar(trimws(input$epq_item))) trimws(input$epq_item) else "Item 1"

        validate(need(!is.na(dem) && !is.na(P_val) && !is.na(K), "Enter demand rate, production rate P, setup cost K, and holding cost inputs."))
        validate(need(dem > 0, "Demand rate must be greater than 0."))
        validate(need(P_val > 0, "Production rate P must be greater than 0."))
        validate(need(K >= 0, "Setup cost K cannot be negative."))
        validate(need(lt >= 0, "Setup lead time cannot be negative."))

        lam_yr <- inv_rate_to_annual(dem, input$epq_dem_unit, wd)
        P_yr <- inv_rate_to_annual(P_val, input$epq_P_unit, wd)
        validate(need(
          P_yr > lam_yr,
          sprintf(
            "Invalid EPQ input: Annual production rate P (%.2f units/yr) must be strictly greater than annual demand lambda (%.2f units/yr).",
            P_yr, lam_yr
          )
        ))

        if (input$epq_h_mode == "direct") {
          h <- input$epq_h
          c_val <- if (!is.null(input$epq_c_opt)) input$epq_c_opt else NA_real_
          validate(need(!is.na(h) && h > 0, "Annual holding cost h must be greater than 0."))
          validate(need(is.na(c_val) || c_val >= 0, "Unit cost c cannot be negative."))
        } else {
          I_pct <- input$epq_I
          c_val <- input$epq_c_req
          validate(need(!is.na(I_pct) && !is.na(c_val) && I_pct > 0 && c_val > 0,
                        "Enter positive annual interest rate I (%) and unit cost c."))
          h <- (I_pct / 100) * c_val
        }

        res_list <- list(inv_calc_epq_row(
          item_lbl, dem, input$epq_dem_unit, P_val, input$epq_P_unit, K, h, c_val, lt, input$epq_lt_unit, wd
        ))
        return(list(rows = res_list, warnings = character(0)))
      } else {
        validate(need(!is.null(input$epq_file), "Upload a CSV or Excel file to evaluate EPQ policies."))
        df <- epq_file_df()
        req(input$epq_col_item, input$epq_col_dem, input$epq_col_P, input$epq_col_K)

        items <- trimws(as.character(df[[input$epq_col_item]]))
        dems <- inv_parse_num_vec(df[[input$epq_col_dem]])
        Ps <- inv_parse_num_vec(df[[input$epq_col_P]])
        Ks <- inv_parse_num_vec(df[[input$epq_col_K]])
        lts <- if (!is.null(input$epq_col_lt) && nzchar(input$epq_col_lt)) {
          inv_parse_num_vec(df[[input$epq_col_lt]])
        } else {
          rep(0, nrow(df))
        }

        if (input$epq_h_mode == "direct") {
          req(input$epq_col_h)
          hs <- inv_parse_num_vec(df[[input$epq_col_h]])
          cs <- if (!is.null(input$epq_col_c_opt) && nzchar(input$epq_col_c_opt)) {
            inv_parse_num_vec(df[[input$epq_col_c_opt]])
          } else {
            rep(NA_real_, nrow(df))
          }
        } else {
          req(input$epq_col_I, input$epq_col_c_req)
          Is <- inv_parse_num_vec(df[[input$epq_col_I]])
          cs <- inv_parse_num_vec(df[[input$epq_col_c_req]])
          hs <- (Is / 100) * cs
        }

        res_list <- list()
        warns <- character(0)
        skipped_bad <- 0
        skipped_P <- 0
        for (i in seq_len(nrow(df))) {
          if (is.na(items[i]) || items[i] == "" || is.na(dems[i]) || is.na(Ps[i]) || is.na(Ks[i]) || is.na(hs[i]) || is.na(lts[i]) ||
              dems[i] <= 0 || Ps[i] <= 0 || Ks[i] < 0 || hs[i] <= 0 || lts[i] < 0 || (!is.na(cs[i]) && cs[i] < 0)) {
            skipped_bad <- skipped_bad + 1
          } else {
            lam_yr <- inv_rate_to_annual(dems[i], input$epq_dem_unit, wd)
            P_yr <- inv_rate_to_annual(Ps[i], input$epq_P_unit, wd)
            if (P_yr <= lam_yr) {
              skipped_P <- skipped_P + 1
            } else {
              res_list[[length(res_list) + 1]] <- inv_calc_epq_row(
                items[i], dems[i], input$epq_dem_unit, Ps[i], input$epq_P_unit, Ks[i], hs[i], cs[i], lts[i], input$epq_lt_unit, wd
              )
            }
          }
        }
        validate(need(length(res_list) >= 1, "No valid EPQ rows found. Ensure P > lambda (in annual units) and no missing/negative inputs."))
        if (skipped_P > 0) warns <- c(warns, sprintf("%d row(s) had P <= lambda and were skipped.", skipped_P))
        if (skipped_bad > 0) warns <- c(warns, sprintf("%d row(s) had missing or negative values and were skipped.", skipped_bad))
        return(list(rows = res_list, warnings = warns))
      }
    })

    output$epq_item_pick_ui <- renderUI({
      rows <- epq_data()$rows
      nms <- sapply(rows, function(x) x$Item)
      selectInput(ns("epq_sel_idx"), "Inspect Item:", choices = stats::setNames(seq_along(nms), nms), selected = 1)
    })

    active_epq <- reactive({
      rows <- epq_data()$rows
      idx <- if (input$epq_mode == "file") suppressWarnings(as.integer(input$epq_sel_idx)) else 1L
      if (is.na(idx) || idx < 1 || idx > length(rows)) idx <- 1L
      rows[[idx]]
    })

    epq_policy_df <- reactive({
      rows <- epq_data()$rows
      do.call(rbind, lapply(rows, function(r) {
        data.frame(
          Item = r$Item,
          Annual_Demand = round(r$Annual_Demand, 2),
          Annual_Prod_Rate_P = round(r$Annual_Prod_Rate_P, 2),
          EPQ_Exact = round(r$EPQ_Exact, 2),
          Lot_Size_Rounded = r$Lot_Size_Q,
          Max_Inventory = round(r$Max_Inventory_Imax, 2),
          Uptime_Days = round(r$Uptime_Days, 2),
          Downtime_Days = round(r$Downtime_Days, 2),
          Cycle_Time_Days = round(r$Cycle_Time_Days, 2),
          Runs_Per_Year = round(r$Runs_Per_Year, 2),
          Setup_Reorder_Point = r$Setup_Reorder_Point,
          Annual_Setup_Cost = round(r$Annual_Setup_Cost, 2),
          Annual_Holding_Cost = round(r$Annual_Holding_Cost, 2),
          Annual_Relevant_Cost = round(r$Annual_Relevant_Cost, 2),
          stringsAsFactors = FALSE
        )
      }))
    })

    output$epq_warning_ui <- renderUI({
      msgs <- epq_data()$warnings
      if (length(msgs) > 0) inv_warning_box(paste(msgs, collapse = " "))
    })

    output$epq_summary_ui <- renderUI({
      r <- active_epq()
      if (r$Lead_Time_Years > 0) {
        trig <- sprintf("when stock hits %d units (%s)", r$Setup_Reorder_Point, tolower(r$Trigger_Phase))
      } else {
        trig <- "when stock reaches 0 units"
      }
      inv_summary_box(sprintf(
        "Produce %d units per run %s; each run lasts %.1f days with %.1f days of downtime (peak stock %.1f units), costing $%s/year.",
        r$Lot_Size_Q, trig, r$Uptime_Days, r$Downtime_Days, r$Max_Inventory_Imax, inv_fmt_num(r$Annual_Relevant_Cost)
      ))
    })

    output$epq_result_table <- renderTable({
      r <- active_epq()
      metrics <- c(
        "Item",
        "Annual Demand lambda (units/year)",
        "Annual Production Rate P (units/year)",
        "Production Utilization (lambda / P)",
        "Holding Cost h ($/unit/year)",
        "Exact EPQ (unrounded)",
        "Lot Size Q* (rounded up)",
        "Maximum Inventory (I_max)",
        "Runs per Year (N)",
        "Uptime / Production Time (T1)",
        "Downtime / Depletion Time (T2)",
        "Total Cycle Time (T = T1 + T2)",
        "Setup Reorder Point (R, rounded up)",
        "Annual Setup Cost (rounded Q*)",
        "Annual Holding Cost (rounded Q*)",
        "Annual Relevant Cost: Setup + Hold (rounded Q*)",
        "Annual Relevant Cost (unrounded Q*)"
      )
      vals <- c(
        r$Item,
        inv_fmt_num(r$Annual_Demand, 2),
        inv_fmt_num(r$Annual_Prod_Rate_P, 2),
        sprintf("%.2f%%", 100 * r$Utilization_rho),
        inv_fmt_num(r$Holding_Cost_h, 4),
        inv_fmt_num(r$EPQ_Exact, 2),
        as.character(r$Lot_Size_Q),
        inv_fmt_num(r$Max_Inventory_Imax, 2),
        inv_fmt_num(r$Runs_Per_Year, 2),
        sprintf("%.2f days | %.2f weeks", r$Uptime_Days, r$Uptime_Years * 52),
        sprintf("%.2f days | %.2f weeks", r$Downtime_Days, r$Downtime_Years * 52),
        sprintf("%.2f days | %.2f weeks", r$Cycle_Time_Days, r$Cycle_Time_Years * 52),
        if (r$Lead_Time_Years > 0) sprintf("%d (%s)", r$Setup_Reorder_Point, r$Trigger_Phase) else "0 (no lead time)",
        paste0("$", inv_fmt_num(r$Annual_Setup_Cost, 2)),
        paste0("$", inv_fmt_num(r$Annual_Holding_Cost, 2)),
        paste0("$", inv_fmt_num(r$Annual_Relevant_Cost, 2)),
        paste0("$", inv_fmt_num(r$Annual_Relevant_Cost_ExactQ, 2))
      )
      if (!is.na(r$Annual_Production_Cost)) {
        metrics <- c(metrics, "Annual Item Cost (c * lambda)", "Total Annual Cost incl. Item Cost")
        vals <- c(vals, paste0("$", inv_fmt_num(r$Annual_Production_Cost, 2)),
                  paste0("$", inv_fmt_num(r$Total_Annual_Cost_Incl_Prod, 2)))
      }
      data.frame(Metric = metrics, Value = vals, stringsAsFactors = FALSE)
    }, rownames = FALSE)

    output$epq_plot <- renderPlot({
      r <- active_epq()
      T1 <- r$Uptime_Days
      T2 <- r$Downtime_Days
      TT <- r$Cycle_Time_Days
      Imax <- r$Max_Inventory_Imax
      n_cycles <- 3L

      t_vec <- numeric(0); y_vec <- numeric(0)
      rect_df <- data.frame(xmin = numeric(0), xmax = numeric(0), ymin = numeric(0), ymax = numeric(0), Phase = character(0), stringsAsFactors = FALSE)
      for (k in 0:(n_cycles - 1)) {
        t0 <- k * TT
        t1 <- t0 + T1
        t2 <- (k + 1) * TT
        t_vec <- c(t_vec, t0, t1, t2)
        y_vec <- c(y_vec, 0, Imax, 0)
        rect_df <- rbind(rect_df, data.frame(xmin = t0, xmax = t1, ymin = 0, ymax = Imax * 1.08, Phase = "Production ON (Uptime)", stringsAsFactors = FALSE))
      }
      line_df <- data.frame(Time = t_vec, Inventory = y_vec)

      p <- ggplot() +
        geom_rect(data = rect_df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Phase),
                  alpha = 0.20) +
        geom_line(data = line_df, aes(x = Time, y = Inventory), color = "#16a085", linewidth = 1.2) +
        geom_hline(yintercept = Imax, linetype = "dashed", color = "#2980b9", linewidth = 0.8) +
        annotate("text", x = n_cycles * TT, y = Imax,
                 label = sprintf("I_max = %.1f", Imax),
                 hjust = 1.02, vjust = -0.5, color = "#2980b9", fontface = "bold", size = 3.3)

      if (r$Lead_Time_Years > 0) {
        m_ow <- floor((r$Lead_Time_Years + 1e-9) / r$Cycle_Time_Years)
        tau_mod_d <- max(0, r$Lead_Time_Years - m_ow * r$Cycle_Time_Years) * input$epq_work_days
        if (tau_mod_d <= T2 + 1e-9) {
          t_dot <- T1 + (T2 - tau_mod_d)
        } else {
          t_dot <- TT - tau_mod_d
        }
        trig_df <- data.frame(x = t_dot, y = r$Setup_Reorder_Point)
        p <- p +
          geom_hline(yintercept = r$Setup_Reorder_Point, linetype = "dotted", color = "#c0392b", linewidth = 0.9) +
          geom_point(data = trig_df, aes(x = x, y = y), color = "#c0392b", size = 3.6) +
          annotate("text", x = 0, y = r$Setup_Reorder_Point,
                   label = sprintf("Setup R = %d (%s)", r$Setup_Reorder_Point, r$Trigger_Phase),
                   hjust = -0.05, vjust = -0.5, color = "#c0392b", fontface = "bold", size = 3.2)
      }

      p +
        scale_fill_manual(values = c("Production ON (Uptime)" = "#2ecc71")) +
        theme_minimal() +
        theme(legend.position = "top") +
        labs(
          title = sprintf("EPQ Inventory Level Over Time — %s (Q* = %d, T1 = %.1f d, T2 = %.1f d)",
                          r$Item, r$Lot_Size_Q, T1, T2),
          x = "Time (Working Days)",
          y = "On-Hand Inventory (Units)",
          fill = ""
        )
    })

    output$epq_batch_table <- renderTable({ epq_policy_df() }, digits = 2, na = "", rownames = FALSE)

    output$epq_dl_csv <- downloadHandler(
      filename = function() paste0("epq_policy_", Sys.Date(), ".csv"),
      content = function(file) utils::write.csv(epq_policy_df(), file, row.names = FALSE)
    )
    output$epq_dl_xlsx <- downloadHandler(
      filename = function() paste0("epq_policy_", Sys.Date(), ".xlsx"),
      content = function(file) inv_write_xlsx(epq_policy_df(), file)
    )
  })
}

# ==============================================================================
# SUB-MODULE 4: ALL-UNITS QUANTITY DISCOUNT
# ==============================================================================
inv_discount_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Quantity Discount Inputs"),
      fluidRow(
        column(6, selectInput(ns("disc_dem_unit"), "Demand Unit:", choices = inv_time_units, selected = "year")),
        column(6, numericInput(ns("disc_work_days"), "Working Days/Yr:", value = 250, min = 1, max = 366, step = 1))
      ),
      numericInput(ns("disc_dem"), "Demand (per selected unit):", value = NA, min = 0),
      numericInput(ns("disc_K"), "Ordering Cost K ($/order):", value = NA, min = 0),
      radioButtons(
        ns("disc_h_mode"), "Holding Cost Entry:",
        choices = c("Interest rate I (%) x Unit price c_j" = "rate", "Fixed h ($/unit/year)" = "direct"),
        inline = FALSE
      ),
      conditionalPanel(
        condition = "input.disc_h_mode == 'rate'",
        ns = ns,
        numericInput(ns("disc_I"), "Annual Interest Rate I (%):", value = NA, min = 0)
      ),
      conditionalPanel(
        condition = "input.disc_h_mode == 'direct'",
        ns = ns,
        numericInput(ns("disc_h"), "Annual Holding Cost h ($/unit/year):", value = NA, min = 0)
      ),
      fluidRow(
        column(6, numericInput(ns("disc_lt"), "Lead Time (optional):", value = 0, min = 0)),
        column(6, selectInput(ns("disc_lt_unit"), "Lead Time Unit:", choices = inv_time_units, selected = "day"))
      ),
      numericInput(ns("disc_plot_max"), "Plot Max Q (blank = auto):", value = NA, min = 1),
      hr(),
      h5("Upload Price Breaks (optional CSV / Excel)"),
      helpText("Columns: Min_Qty, Max_Qty (blank or Inf = no upper limit), Unit_Price."),
      fileInput(ns("disc_file"), NULL, accept = c(".csv", ".xls", ".xlsx")),
      downloadButton(ns("disc_dl_xlsx"), "Download Table (.xlsx)"),
      downloadButton(ns("disc_dl_csv"), "Download Table (.csv)")
    ),
    mainPanel(
      h4("Editable Price Break Table (All-Units Discount)"),
      helpText("Inclusive integer bounds (e.g., Row 1: 1 to 499 | Row 2: 500 to 999 | Row 3: 1000 to Inf). Leave Max Qty blank or enter Inf for an open-ended top tier."),
      div(
        style = "background:#f8f9fa; padding:10px 12px; border:1px solid #dee2e6; border-radius:4px; margin-bottom:10px;",
        fluidRow(
          column(4, tags$strong("Min Qty (inclusive)")),
          column(4, tags$strong("Max Qty (blank/Inf = inf)")),
          column(4, tags$strong("Unit Price ($)"))
        ),
        uiOutput(ns("disc_rows_ui")),
        div(
          style = "margin-top:8px;",
          actionButton(ns("disc_add_row"), "+ Add Range", class = "btn-sm btn-primary"),
          actionButton(ns("disc_rm_row"), "- Remove Last", class = "btn-sm btn-default"),
          actionButton(ns("disc_clear_rows"), "Clear All", class = "btn-sm btn-link")
        )
      ),
      uiOutput(ns("disc_warning_ui")),
      uiOutput(ns("disc_summary_ui")),
      div(style = "overflow-x:auto;", tableOutput(ns("disc_table"))),
      plotOutput(ns("disc_plot"), height = "390px")
    )
  )
}

inv_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    rv <- reactiveValues(
      ranges = data.frame(
        min_q = c("", "", ""),
        max_q = c("", "", ""),
        price = c("", "", ""),
        stringsAsFactors = FALSE
      ),
      version = 0L
    )

    snapshot_ranges <- function() {
      n <- nrow(rv$ranges)
      if (n == 0) return(rv$ranges)
      mins <- character(n); maxs <- character(n); prices <- character(n)
      for (i in seq_len(n)) {
        mv <- input[[paste0("disc_min_", i)]]
        xv <- input[[paste0("disc_max_", i)]]
        pv <- input[[paste0("disc_price_", i)]]
        mins[i] <- if (!is.null(mv)) mv else rv$ranges$min_q[i]
        maxs[i] <- if (!is.null(xv)) xv else rv$ranges$max_q[i]
        prices[i] <- if (!is.null(pv)) pv else rv$ranges$price[i]
      }
      data.frame(min_q = mins, max_q = maxs, price = prices, stringsAsFactors = FALSE)
    }

    observeEvent(input$disc_add_row, {
      cur <- snapshot_ranges()
      rv$ranges <- rbind(cur, data.frame(min_q = "", max_q = "", price = "", stringsAsFactors = FALSE))
      rv$version <- rv$version + 1L
    })

    observeEvent(input$disc_rm_row, {
      cur <- snapshot_ranges()
      if (nrow(cur) > 1) {
        rv$ranges <- cur[-nrow(cur), , drop = FALSE]
        rv$version <- rv$version + 1L
      }
    })

    observeEvent(input$disc_clear_rows, {
      rv$ranges <- data.frame(min_q = c("", ""), max_q = c("", ""), price = c("", ""), stringsAsFactors = FALSE)
      rv$version <- rv$version + 1L
    })

    observeEvent(input$disc_file, {
      req(input$disc_file)
      tryCatch({
        df <- inv_read_table_file(input$disc_file$datapath, input$disc_file$name, in_observer = TRUE)
        if (nrow(df) < 1 || ncol(df) < 3) {
          stop("Price break file must have at least 1 row and 3 columns (Min_Qty, Max_Qty, Unit_Price).", call. = FALSE)
        }
        cols <- names(df)
        c_min <- inv_guess_col(cols, c("min", "from", "lower", "start"), 1)
        c_max <- inv_guess_col(cols, c("max", "to", "upper", "end"), 2)
        c_pri <- inv_guess_col(cols, c("price", "cost", "unit"), 3)
        max_chr <- as.character(df[[c_max]])
        max_chr[is.na(max_chr)] <- ""
        rv$ranges <- data.frame(
          min_q = as.character(df[[c_min]]),
          max_q = max_chr,
          price = as.character(df[[c_pri]]),
          stringsAsFactors = FALSE
        )
        rv$version <- rv$version + 1L
        showNotification(sprintf("Loaded %d price break row(s).", nrow(df)), type = "message")
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 8)
      })
    })

    output$disc_rows_ui <- renderUI({
      rv$version
      df <- isolate(rv$ranges)
      rows_ui <- lapply(seq_len(nrow(df)), function(i) {
        fluidRow(
          style = "margin-bottom:4px;",
          column(4, textInput(ns(paste0("disc_min_", i)), label = NULL, value = df$min_q[i], placeholder = if (i == 1) "e.g., 1" else "")),
          column(4, textInput(ns(paste0("disc_max_", i)), label = NULL, value = df$max_q[i], placeholder = if (i == nrow(df)) "blank or Inf" else "")),
          column(4, textInput(ns(paste0("disc_price_", i)), label = NULL, value = df$price[i], placeholder = "e.g., 10.00"))
        )
      })
      do.call(tagList, rows_ui)
    })

    disc_res <- reactive({
      wd <- input$disc_work_days
      dem <- input$disc_dem
      K <- input$disc_K
      lt <- if (!is.na(input$disc_lt)) input$disc_lt else 0
      validate(need(!is.na(wd) && wd > 0, "Working days per year must be positive."))
      validate(need(!is.na(dem) && !is.na(K), "Enter demand, ordering cost K, holding cost parameter, and price break ranges."))
      validate(need(dem > 0, "Demand must be greater than 0."))
      validate(need(K >= 0, "Ordering cost K cannot be negative."))
      validate(need(lt >= 0, "Lead time cannot be negative."))

      if (input$disc_h_mode == "rate") {
        I_pct <- input$disc_I
        validate(need(!is.na(I_pct) && I_pct > 0, "Annual interest rate I (%) must be greater than 0."))
        fixed_h <- NA_real_
      } else {
        fixed_h <- input$disc_h
        validate(need(!is.na(fixed_h) && fixed_h > 0, "Fixed annual holding cost h must be greater than 0."))
        I_pct <- NA_real_
      }

      n_rows <- nrow(rv$ranges)
      mins <- numeric(0); maxs <- numeric(0); prices <- numeric(0)
      raw_empty <- 0
      for (i in seq_len(n_rows)) {
        mv <- input[[paste0("disc_min_", i)]]
        xv <- input[[paste0("disc_max_", i)]]
        pv <- input[[paste0("disc_price_", i)]]
        if (is.null(mv)) mv <- rv$ranges$min_q[i]
        if (is.null(xv)) xv <- rv$ranges$max_q[i]
        if (is.null(pv)) pv <- rv$ranges$price[i]
        mt <- trimws(mv); xt <- trimws(xv); pt <- trimws(pv)

        if (mt == "" && xt == "" && pt == "") {
          raw_empty <- raw_empty + 1
          next
        }
        validate(need(mt != "" && pt != "", sprintf("Range row %d is missing Min Qty or Unit Price.", i)))
        m_num <- suppressWarnings(as.numeric(gsub("[\\$,\\s]", "", mt)))
        p_num <- suppressWarnings(as.numeric(gsub("[\\$,\\s]", "", pt)))
        validate(need(!is.na(m_num) && !is.na(p_num), sprintf("Range row %d has non-numeric Min Qty or Unit Price.", i)))
        validate(need(m_num >= 0, sprintf("Range row %d Min Qty cannot be negative.", i)))
        validate(need(p_num > 0, sprintf("Range row %d Unit Price must be greater than 0.", i)))

        if (xt == "" || toupper(xt) %in% c("INF", "+INF", "INFINITY")) {
          x_num <- Inf
        } else {
          x_num <- suppressWarnings(as.numeric(gsub("[\\$,\\s]", "", xt)))
          validate(need(!is.na(x_num), sprintf("Range row %d Max Qty must be numeric, blank, or 'Inf'.", i)))
          validate(need(x_num >= m_num, sprintf("Range row %d Max Qty (%.0f) must be >= Min Qty (%.0f).", i, x_num, m_num)))
        }

        mins <- c(mins, m_num)
        maxs <- c(maxs, x_num)
        prices <- c(prices, p_num)
      }

      validate(need(length(mins) >= 1, "Fill in at least 1 price break row (Min Qty, Max Qty, Unit Price)."))

      warns <- character(0)
      if (length(mins) >= 2) {
        for (j in 2:length(mins)) {
          validate(need(
            mins[j] > mins[j - 1],
            sprintf("Price breaks are not in strictly increasing order: row %d Min Qty (%.0f) must be greater than row %d Min Qty (%.0f).",
                    j, mins[j], j - 1, mins[j - 1])
          ))
          if (is.finite(maxs[j - 1]) && maxs[j - 1] >= mins[j]) {
            validate(need(
              FALSE,
              sprintf("Overlapping price break ranges: row %d Max Qty (%.0f) >= row %d Min Qty (%.0f). Use inclusive non-overlapping bounds (e.g., 1-499, 500-999).",
                      j - 1, maxs[j - 1], j, mins[j])
            ))
          }
          if (is.finite(maxs[j - 1]) && mins[j] > maxs[j - 1] + 1) {
            warns <- c(warns, sprintf("Gap detected between row %d (max %.0f) and row %d (min %.0f).", j - 1, maxs[j - 1], j, mins[j]))
          }
          if (prices[j] > prices[j - 1]) {
            warns <- c(warns, sprintf("Unit price increases at row %d ($%.2f > $%.2f); verify if this was intended.", j, prices[j], prices[j - 1]))
          }
        }
      }

      lam <- inv_rate_to_annual(dem, input$disc_dem_unit, wd)
      tau_yr <- inv_duration_to_years(lt, input$disc_lt_unit, wd)

      res_rows <- lapply(seq_along(mins), function(j) {
        p_j <- prices[j]
        h_j <- if (input$disc_h_mode == "rate") (I_pct / 100) * p_j else fixed_h
        eoq_c <- sqrt(2 * K * lam / h_j)
        eoq_r <- max(1, inv_ceil_safe(eoq_c))
        eff_min <- max(1, inv_ceil_safe(mins[j]))
        eff_max <- if (is.finite(maxs[j])) floor(maxs[j] + 1e-9) else Inf
        validate(need(eff_min <= eff_max, sprintf("Range row %d has no positive integer order quantity.", j)))

        if (eoq_c < eff_min - 1e-9) {
          realizable <- "No (below min)"
          is_real <- FALSE
          q_cand <- eff_min
        } else if (is.finite(eff_max) && eoq_c > eff_max + 1e-9) {
          realizable <- "No (above max)"
          is_real <- FALSE
          q_cand <- eff_max
        } else {
          is_real <- TRUE
          if (is.finite(eff_max) && eoq_r > eff_max) {
            realizable <- "Yes (clamped to max)"
            q_cand <- eff_max
          } else {
            realizable <- "Yes"
            q_cand <- eoq_r
          }
        }

        purch <- p_j * lam
        ord_c <- K * lam / q_cand
        hold_c <- h_j * q_cand / 2
        tot_c <- purch + ord_c + hold_c
        range_lbl <- if (is.finite(maxs[j])) sprintf("%.0f to %.0f", mins[j], maxs[j]) else sprintf(">= %.0f", mins[j])

        data.frame(
          Tier = j,
          Range = range_lbl,
          Min_Eff = eff_min,
          Max_Eff = eff_max,
          Unit_Price = p_j,
          Holding_Cost_h = h_j,
          EOQ_Exact = eoq_c,
          EOQ_Rounded = eoq_r,
          Realizable = realizable,
          Is_Real = is_real,
          Candidate_Q = q_cand,
          Purchase_Cost = purch,
          Ordering_Cost = ord_c,
          Holding_Cost = hold_c,
          Total_Annual_Cost = tot_c,
          stringsAsFactors = FALSE
        )
      })
      tbl <- do.call(rbind, res_rows)
      best_idx <- which.min(tbl$Total_Annual_Cost)
      tbl$Status <- ifelse(seq_len(nrow(tbl)) == best_idx, "BEST POLICY", "")
      best_row <- tbl[best_idx, , drop = FALSE]

      T_yr <- best_row$Candidate_Q / lam
      DL <- lam * tau_yr
      m_ow <- floor((DL + 1e-9) / best_row$Candidate_Q)
      R_oh <- max(0, inv_ceil_safe(max(0, DL - m_ow * best_row$Candidate_Q)))

      list(
        table = tbl, best = best_row, lam = lam, K = K,
        T_weeks = T_yr * 52, T_days = T_yr * wd,
        tau_yr = tau_yr, m_ow = m_ow, R_oh = R_oh,
        R_pos = max(0, inv_ceil_safe(DL)), warnings = warns
      )
    })

    disc_export_df <- reactive({
      t <- disc_res()$table
      t[, c("Tier", "Range", "Unit_Price", "Holding_Cost_h", "EOQ_Exact", "Realizable",
            "Candidate_Q", "Purchase_Cost", "Ordering_Cost", "Holding_Cost", "Total_Annual_Cost", "Status")]
    })

    output$disc_warning_ui <- renderUI({
      msgs <- disc_res()$warnings
      if (length(msgs) > 0) inv_warning_box(paste(msgs, collapse = " "))
    })

    output$disc_summary_ui <- renderUI({
      r <- disc_res()
      b <- r$best
      lt_str <- if (r$tau_yr > 0) {
        if (r$m_ow >= 1) sprintf("when on-hand stock falls to %d units (%d order(s) on the way)", r$R_oh, r$m_ow)
        else sprintf("when stock falls to %d units", r$R_oh)
      } else {
        "each cycle"
      }
      inv_summary_box(sprintf(
        "Order %d units at $%s/unit (Tier %d) %s; this happens about every %.1f weeks, for a total annual cost of $%s (including purchase cost).",
        b$Candidate_Q, inv_fmt_num(b$Unit_Price, 2), b$Tier, lt_str, r$T_weeks, inv_fmt_num(b$Total_Annual_Cost, 2)
      ))
    })

    output$disc_table <- renderTable({
      df <- disc_export_df()
      colnames(df) <- c(
        "Tier", "Qty Range", "Unit Price ($)", "h_j ($/unit/yr)", "Raw EOQ", "Realizable?",
        "Candidate Q", "Purchase Cost", "Ordering Cost", "Holding Cost", "Total Annual Cost", "Status"
      )
      df
    }, digits = 2, rownames = FALSE)

    output$disc_plot <- renderPlot({
      r <- disc_res()
      tbl <- r$table
      b <- r$best
      finite_maxs <- tbl$Max_Eff[is.finite(tbl$Max_Eff)]
      auto_max <- max(
        b$Candidate_Q * 1.45,
        max(tbl$EOQ_Exact) * 1.5,
        max(tbl$Min_Eff) * 1.35,
        if (length(finite_maxs) > 0) max(finite_maxs) * 1.25 else 100
      )
      q_max <- if (!is.na(input$disc_plot_max) && input$disc_plot_max > 0) input$disc_plot_max else auto_max
      q_min <- max(1, min(min(tbl$EOQ_Exact) * 0.35, min(tbl$Min_Eff) * 0.5, b$Candidate_Q * 0.3))
      if (q_min >= q_max) q_min <- 1
      q_grid <- seq(q_min, q_max, length.out = 250)

      curve_list <- list()
      for (j in seq_len(nrow(tbl))) {
        p_j <- tbl$Unit_Price[j]
        h_j <- tbl$Holding_Cost_h[j]
        tc_all <- p_j * r$lam + r$K * r$lam / q_grid + h_j * q_grid / 2
        feas <- (q_grid >= tbl$Min_Eff[j]) & (q_grid <= tbl$Max_Eff[j])
        lbl <- sprintf("Tier %d ($%.2f)", tbl$Tier[j], p_j)
        curve_list[[length(curve_list) + 1]] <- data.frame(
          Q = q_grid, TC = tc_all, Tier_Label = lbl, Feasible = feas, stringsAsFactors = FALSE
        )
      }
      cdf <- do.call(rbind, curve_list)
      eoq_pts <- data.frame(
        Q = tbl$EOQ_Exact,
        TC = tbl$Unit_Price * r$lam + r$K * r$lam / tbl$EOQ_Exact + tbl$Holding_Cost_h * tbl$EOQ_Exact / 2,
        Tier_Label = sprintf("Tier %d ($%.2f)", tbl$Tier, tbl$Unit_Price),
        Is_Real = as.character(tbl$Is_Real),
        stringsAsFactors = FALSE
      )
      eoq_pts <- eoq_pts[eoq_pts$Q >= q_min & eoq_pts$Q <= q_max, , drop = FALSE]
      best_pt <- data.frame(
        Q = b$Candidate_Q, TC = b$Total_Annual_Cost,
        lbl = sprintf("Best: Q* = %d\nTC = $%s", b$Candidate_Q, inv_fmt_num(b$Total_Annual_Cost, 0))
      )
      brk_q <- tbl$Min_Eff[tbl$Min_Eff > q_min & tbl$Min_Eff < q_max & tbl$Tier > 1]

      # Clip y-axis gently so extreme small-Q 1/Q spikes don't crush price curve separation
      y_low <- min(cdf$TC) * 0.97
      y_med_cap <- max(tbl$Total_Annual_Cost) * 1.15
      y_hi <- min(max(cdf$TC), max(y_med_cap, stats::quantile(cdf$TC, 0.92)))

      p <- ggplot() +
        geom_line(data = cdf[!cdf$Feasible, , drop = FALSE],
                  aes(x = Q, y = TC, color = Tier_Label),
                  linetype = "dashed", linewidth = 0.7, alpha = 0.45) +
        geom_line(data = cdf[cdf$Feasible, , drop = FALSE],
                  aes(x = Q, y = TC, color = Tier_Label),
                  linewidth = 1.3) +
        geom_point(data = eoq_pts, aes(x = Q, y = TC, color = Tier_Label, shape = Is_Real), size = 3.2, stroke = 1.1) +
        geom_point(data = best_pt, aes(x = Q, y = TC), color = "#c0392b", size = 5.5, shape = 8, stroke = 1.6) +
        geom_text(data = best_pt, aes(x = Q, y = TC, label = lbl),
                  vjust = -0.8, hjust = 0.5, fontface = "bold", color = "#c0392b", size = 3.4) +
        scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1), guide = "none") +
        coord_cartesian(ylim = c(y_low, y_hi)) +
        theme_minimal() +
        theme(legend.position = "top") +
        labs(
          title = "All-Units Quantity Discount Cost Curves (Solid = Realizable Range, Dashed = Non-Realizable)",
          x = "Order Quantity (Q)",
          y = "Total Annual Cost incl. Purchase ($/year)",
          color = "Price Tier"
        )

      if (length(brk_q) > 0) {
        p <- p + geom_vline(xintercept = brk_q, linetype = "dotted", color = "gray45")
      }
      p
    })

    output$disc_dl_csv <- downloadHandler(
      filename = function() paste0("quantity_discount_", Sys.Date(), ".csv"),
      content = function(file) utils::write.csv(disc_export_df(), file, row.names = FALSE)
    )
    output$disc_dl_xlsx <- downloadHandler(
      filename = function() paste0("quantity_discount_", Sys.Date(), ".xlsx"),
      content = function(file) inv_write_xlsx(disc_export_df(), file)
    )
  })
}

# ==============================================================================
# SUB-MODULE 5: SINGLE PERIOD (NEWSVENDOR)
# ==============================================================================
inv_newsvendor_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Newsvendor (Single Period) Inputs"),
      numericInput(ns("nv_c"), "Unit Cost c ($):", value = NA, min = 0),
      numericInput(ns("nv_p"), "Selling Price p ($):", value = NA, min = 0),
      numericInput(ns("nv_s"), "Salvage Value s ($):", value = NA, min = 0),
      numericInput(ns("nv_g"), "Penalty / Goodwill Loss g (optional, $):", value = 0, min = 0),
      numericInput(ns("nv_u"), "Starting Inventory u (units):", value = 0, min = 0),
      hr(),
      radioButtons(
        ns("nv_dist"), "Demand Distribution:",
        choices = c("Normal (Mean & SD)" = "normal", "Discrete Table" = "discrete"),
        inline = TRUE
      ),
      conditionalPanel(
        condition = "input.nv_dist == 'normal'",
        ns = ns,
        numericInput(ns("nv_mu"), "Demand Mean (mu):", value = NA, min = 0),
        numericInput(ns("nv_sd"), "Demand Std. Dev. (sigma):", value = NA, min = 0)
      ),
      conditionalPanel(
        condition = "input.nv_dist == 'discrete'",
        ns = ns,
        radioButtons(
          ns("nv_disc_src"), "Discrete Demand Source:",
          choices = c("Manual Entry" = "manual", "Upload CSV / Excel" = "file"),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.nv_disc_src == 'manual'",
          ns = ns,
          textAreaInput(
            ns("nv_disc_txt"), "Demand, Probability (one per line):",
            value = "", rows = 6,
            placeholder = "50, 0.15\n60, 0.35\n70, 0.30\n80, 0.20"
          )
        ),
        conditionalPanel(
          condition = "input.nv_disc_src == 'file'",
          ns = ns,
          fileInput(ns("nv_file"), "Upload Demand Table (CSV / Excel):", accept = c(".csv", ".xls", ".xlsx")),
          uiOutput(ns("nv_col_map_ui"))
        )
      ),
      hr(),
      downloadButton(ns("nv_dl_xlsx"), "Download Policy (.xlsx)"),
      downloadButton(ns("nv_dl_csv"), "Download Policy (.csv)")
    ),
    mainPanel(
      h4("Newsvendor Policy Results"),
      uiOutput(ns("nv_warning_ui")),
      uiOutput(ns("nv_summary_ui")),
      tableOutput(ns("nv_result_table")),
      conditionalPanel(
        condition = "input.nv_dist == 'normal'",
        ns = ns,
        plotOutput(ns("nv_normal_plot"), height = "340px")
      ),
      conditionalPanel(
        condition = "input.nv_dist == 'discrete'",
        ns = ns,
        fluidRow(
          column(6, plotOutput(ns("nv_pmf_plot"), height = "310px")),
          column(6, plotOutput(ns("nv_cdf_plot"), height = "310px"))
        ),
        hr(),
        h5("Discrete Demand Evaluation Table"),
        div(style = "overflow-x:auto;", tableOutput(ns("nv_disc_table")))
      )
    )
  )
}

inv_newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    nv_file_df <- reactive({
      req(input$nv_file)
      df <- inv_read_table_file(input$nv_file$datapath, input$nv_file$name)
      validate(need(nrow(df) >= 1 && ncol(df) >= 2, "Uploaded discrete demand file must have at least 1 row and 2 columns (Demand, Probability)."))
      df
    })

    output$nv_col_map_ui <- renderUI({
      df <- nv_file_df()
      cols <- names(df)
      tagList(
        selectInput(ns("nv_col_d"), "Demand Column:", choices = cols,
                    selected = inv_guess_col(cols, c("demand", "qty", "units", "sales", "^d$"), 1)),
        selectInput(ns("nv_col_p"), "Probability Column:", choices = cols,
                    selected = inv_guess_col(cols, c("prob", "^p$", "freq", "weight", "chance"), 2))
      )
    })

    nv_res <- reactive({
      c_val <- input$nv_c
      p_val <- input$nv_p
      s_val <- input$nv_s
      g_val <- if (!is.na(input$nv_g)) input$nv_g else 0
      u_val <- if (!is.na(input$nv_u)) input$nv_u else 0

      validate(need(!is.na(c_val) && !is.na(p_val) && !is.na(s_val), "Enter unit cost c, selling price p, and salvage value s."))
      validate(need(c_val >= 0 && p_val >= 0 && s_val >= 0 && g_val >= 0 && u_val >= 0,
                    "Cost, price, salvage value, penalty cost, and starting inventory cannot be negative."))

      c_o <- c_val - s_val
      c_u <- p_val - c_val + g_val
      validate(need(c_o > 0, sprintf("Invalid economics: unit cost c ($%.2f) must exceed salvage value s ($%.2f) so that c_o > 0.", c_val, s_val)))
      validate(need(c_u > 0, sprintf("Invalid economics: selling price + penalty ($%.2f) must exceed unit cost c ($%.2f) so that c_u > 0.", p_val + g_val, c_val)))
      cr <- c_u / (c_u + c_o)

      warns <- character(0)

      if (input$nv_dist == "normal") {
        mu <- input$nv_mu
        sd <- input$nv_sd
        validate(need(!is.na(mu) && !is.na(sd), "Enter normal demand mean (mu) and standard deviation (sigma)."))
        validate(need(mu >= 0, "Demand mean (mu) cannot be negative."))
        validate(need(sd > 0, "Standard deviation (sigma) must be greater than 0."))

        z_star <- stats::qnorm(cr)
        Q_cont <- mu + z_star * sd
        Q_star <- max(0, inv_ceil_safe(max(0, Q_cont)))
        order_qty <- max(0, inv_ceil_safe(max(0, Q_star - u_val)))
        ss_signed <- Q_star - mu
        ss_rounded <- max(0, inv_ceil_safe(max(0, Q_star - mu)))

        eff_Q <- max(Q_star, u_val)
        z_r <- (eff_Q - mu) / sd
        L_z <- stats::dnorm(z_r) - z_r * (1 - stats::pnorm(z_r))
        exp_short <- sd * L_z
        exp_over <- eff_Q - mu + exp_short
        exp_sales <- mu - exp_short
        exp_ou_cost <- c_o * exp_over + c_u * exp_short
        exp_profit <- (p_val - c_val) * mu - exp_ou_cost
        svc_lvl <- stats::pnorm(z_r)
        if (u_val > Q_star) {
          warns <- c(warns, sprintf("Starting inventory (%g) exceeds optimal target Q* (%d). Order 0 units; expected metrics reflect holding %g units.", u_val, Q_star, eff_Q))
        }

        list(
          mode = "normal", c_o = c_o, c_u = c_u, cr = cr, u = u_val,
          mu = mu, sd = sd, z_star = z_star, Q_cont = Q_cont, Q_star = Q_star,
          order_qty = order_qty, ss_signed = ss_signed, ss_rounded = ss_rounded,
          svc_lvl = svc_lvl, exp_sales = exp_sales, exp_over = exp_over,
          exp_short = exp_short, exp_ou_cost = exp_ou_cost, exp_profit = exp_profit,
          p = p_val, c = c_val, s = s_val, g = g_val, warnings = warns
        )
      } else {
        if (input$nv_disc_src == "manual") {
          validate(need(nzchar(trimws(input$nv_disc_txt)), "Enter demand and probability pairs (one per line)."))
          lines <- inv_nonempty_lines(input$nv_disc_txt)
          validate(need(length(lines) >= 1, "Enter at least 1 demand-probability pair."))
          d_vec <- numeric(length(lines)); pr_vec <- numeric(length(lines))
          for (i in seq_along(lines)) {
            parts <- inv_split_line(lines[i])
            validate(need(length(parts) == 2, sprintf("Line %d must have 2 values: Demand, Probability.", i)))
            dv <- suppressWarnings(as.numeric(parts[1]))
            pv <- suppressWarnings(as.numeric(parts[2]))
            validate(need(!is.na(dv) && !is.na(pv), sprintf("Line %d contains non-numeric values.", i)))
            d_vec[i] <- dv; pr_vec[i] <- pv
          }
        } else {
          validate(need(!is.null(input$nv_file), "Upload a CSV or Excel file with Demand and Probability columns."))
          df <- nv_file_df()
          req(input$nv_col_d, input$nv_col_p)
          d_vec <- inv_parse_num_vec(df[[input$nv_col_d]])
          pr_vec <- inv_parse_num_vec(df[[input$nv_col_p]])
          validate(need(!any(is.na(d_vec) | is.na(pr_vec)), "Uploaded demand table contains missing or non-numeric entries."))
        }

        validate(need(all(d_vec >= 0), "Demand values cannot be negative."))
        validate(need(all(pr_vec >= 0), "Probabilities cannot be negative."))
        p_sum <- sum(pr_vec)
        validate(need(p_sum > 0, "Sum of probabilities must be greater than 0."))
        if (abs(p_sum - 1) > 1e-4) {
          warns <- c(warns, sprintf("Probabilities summed to %.4f (expected 1.0000); values were normalized automatically.", p_sum))
          pr_vec <- pr_vec / p_sum
        }

        agg <- stats::aggregate(pr_vec ~ d_vec, FUN = sum)
        colnames(agg) <- c("Demand", "Prob")
        agg <- agg[order(agg$Demand), , drop = FALSE]
        rownames(agg) <- NULL
        agg$CDF <- cumsum(agg$Prob)

        opt_idx <- which(agg$CDF >= cr - 1e-12)[1]
        Q_star <- max(0, inv_ceil_safe(agg$Demand[opt_idx]))
        order_qty <- max(0, inv_ceil_safe(max(0, Q_star - u_val)))
        mu_d <- sum(agg$Demand * agg$Prob)

        # Evaluate expected overage, shortage, cost & profit at each demand point Q
        eval_q <- function(q) {
          ov <- sum(agg$Prob * pmax(0, q - agg$Demand))
          sh <- sum(agg$Prob * pmax(0, agg$Demand - q))
          sa <- sum(agg$Prob * pmin(q, agg$Demand))
          ou_c <- c_o * ov + c_u * sh
          prof <- p_val * sa + s_val * ov - g_val * sh - c_val * q
          c(ov = ov, sh = sh, sa = sa, ou_c = ou_c, prof = prof)
        }
        ev_mat <- t(sapply(agg$Demand, eval_q))
        agg$Exp_Overage <- ev_mat[, "ov"]
        agg$Exp_Shortage <- ev_mat[, "sh"]
        agg$Exp_OU_Cost <- ev_mat[, "ou_c"]
        agg$Exp_Profit <- ev_mat[, "prof"]
        agg$Status <- ifelse(seq_len(nrow(agg)) == opt_idx, "OPTIMAL Q*", "")

        eff_Q <- max(Q_star, u_val)
        opt_eval <- eval_q(eff_Q)
        svc_lvl <- sum(agg$Prob[agg$Demand <= eff_Q + 1e-9])
        if (u_val > Q_star) {
          warns <- c(warns, sprintf("Starting inventory (%g) exceeds optimal target Q* (%d). Order 0 units; expected metrics reflect holding %g units.", u_val, Q_star, eff_Q))
        }

        list(
          mode = "discrete", c_o = c_o, c_u = c_u, cr = cr, u = u_val,
          mu = mu_d, Q_star = Q_star, order_qty = order_qty,
          ss_signed = Q_star - mu_d, ss_rounded = max(0, inv_ceil_safe(max(0, Q_star - mu_d))),
          svc_lvl = svc_lvl, exp_sales = opt_eval[["sa"]], exp_over = opt_eval[["ov"]],
          exp_short = opt_eval[["sh"]], exp_ou_cost = opt_eval[["ou_c"]],
          exp_profit = opt_eval[["prof"]], table = agg, opt_idx = opt_idx,
          p = p_val, c = c_val, s = s_val, g = g_val, warnings = warns
        )
      }
    })

    nv_export_df <- reactive({
      r <- nv_res()
      data.frame(
        Metric = c(
          "Distribution", "Overage Cost (c_o = c - s)", "Underage Cost (c_u = p - c + g)",
          "Critical Ratio (CR)", "Order-Up-To Target Q* (rounded up)", "Starting Inventory (u)",
          "Quantity to Order (max(0, Q* - u))", "Expected Sales", "Expected Leftover",
          "Expected Shortage", "Expected Over/Under Cost", "Expected Profit", "In-Stock Probability P(D <= Q*)"
        ),
        Value = c(
          r$mode, round(r$c_o, 4), round(r$c_u, 4), round(r$cr, 4), r$Q_star, r$u,
          r$order_qty, round(r$exp_sales, 2), round(r$exp_over, 2), round(r$exp_short, 2),
          round(r$exp_ou_cost, 2), round(r$exp_profit, 2), round(r$svc_lvl, 4)
        ),
        stringsAsFactors = FALSE
      )
    })

    output$nv_warning_ui <- renderUI({
      msgs <- nv_res()$warnings
      if (length(msgs) > 0) inv_warning_box(paste(msgs, collapse = " "))
    })

    output$nv_summary_ui <- renderUI({
      r <- nv_res()
      if (r$u > 0) {
        if (r$order_qty == 0) {
          inv_summary_box(sprintf(
            "Starting inventory (%g units) already covers target Q* (%d units), so order 0 units; expected profit is $%s.",
            r$u, r$Q_star, inv_fmt_num(r$exp_profit, 2)
          ))
        } else {
          inv_summary_box(sprintf(
            "With %g units already on hand, order %d units to reach target Q* = %d units; expected profit is $%s (expected over/under cost = $%s).",
            r$u, r$order_qty, r$Q_star, inv_fmt_num(r$exp_profit, 2), inv_fmt_num(r$exp_ou_cost, 2)
          ))
        }
      } else {
        inv_summary_box(sprintf(
          "Order %d units for the single period (CR = %.2f%%, in-stock prob. = %.1f%%); expected profit is $%s (expected over/under cost = $%s).",
          r$order_qty, 100 * r$cr, 100 * r$svc_lvl, inv_fmt_num(r$exp_profit, 2), inv_fmt_num(r$exp_ou_cost, 2)
        ))
      }
    })

    output$nv_result_table <- renderTable({
      r <- nv_res()
      metrics <- c(
        "Overage Cost: c_o = c - s",
        "Underage Cost: c_u = p - c + g",
        "Critical Ratio: CR = c_u / (c_u + c_o)"
      )
      vals <- c(
        paste0("$", inv_fmt_num(r$c_o, 2)),
        paste0("$", inv_fmt_num(r$c_u, 2)),
        sprintf("%.4f (%.2f%%)", r$cr, 100 * r$cr)
      )
      if (r$mode == "normal") {
        metrics <- c(metrics, "Optimal z* = Phi^-1(CR)", "Unrounded Q*", "Mean Demand (mu)", "Safety Stock (rounded up, min 0)")
        vals <- c(vals, sprintf("%.4f", r$z_star), inv_fmt_num(r$Q_cont, 2), inv_fmt_num(r$mu, 2), as.character(r$ss_rounded))
      } else {
        metrics <- c(metrics, "Expected Demand (E[D])")
        vals <- c(vals, inv_fmt_num(r$mu, 2))
      }
      metrics <- c(
        metrics,
        "Order-Up-To Target Q* (rounded up)",
        "Starting Inventory (u)",
        "Quantity to Order: max(0, Q* - u)",
        "In-Stock Probability P(D <= Q*)",
        "Expected Sales",
        "Expected Leftover (Overage)",
        "Expected Shortage (Underage)",
        "Expected Over + Under Cost (rounded Q*)",
        "Expected Profit (rounded Q*)"
      )
      vals <- c(
        vals,
        as.character(r$Q_star),
        inv_fmt_num(r$u, 2),
        as.character(r$order_qty),
        sprintf("%.2f%%", 100 * r$svc_lvl),
        inv_fmt_num(r$exp_sales, 2),
        inv_fmt_num(r$exp_over, 2),
        inv_fmt_num(r$exp_short, 2),
        paste0("$", inv_fmt_num(r$exp_ou_cost, 2)),
        paste0("$", inv_fmt_num(r$exp_profit, 2))
      )
      data.frame(Metric = metrics, Value = vals, stringsAsFactors = FALSE)
    }, rownames = FALSE)

    output$nv_normal_plot <- renderPlot({
      r <- nv_res()
      x_min <- max(0, min(r$mu - 3.8 * r$sd, r$Q_star - 1.2 * r$sd))
      x_max <- max(r$mu + 3.8 * r$sd, r$Q_star + 1.2 * r$sd)
      xs <- seq(x_min, x_max, length.out = 300)
      df <- data.frame(x = xs, y = stats::dnorm(xs, mean = r$mu, sd = r$sd))

      p <- ggplot(df, aes(x = x, y = y)) +
        geom_area(data = df[df$x <= r$Q_star, , drop = FALSE], fill = "#2ecc71", alpha = 0.38) +
        geom_area(data = df[df$x >= r$Q_star, , drop = FALSE], fill = "#e74c3c", alpha = 0.32) +
        geom_line(color = "#2c3e50", linewidth = 1.1) +
        geom_vline(xintercept = r$mu, linetype = "dotted", color = "#2980b9", linewidth = 0.9) +
        geom_vline(xintercept = r$Q_star, linetype = "dashed", color = "#16a085", linewidth = 1.1) +
        annotate("text", x = r$mu, y = max(df$y) * 1.03,
                 label = sprintf("mu = %.1f", r$mu), color = "#2980b9", size = 3.3, fontface = "bold") +
        annotate("text", x = r$Q_star, y = max(df$y) * 0.88,
                 label = sprintf("Q* = %d\nP(D<=Q*) = %.1f%%", r$Q_star, 100 * r$svc_lvl),
                 hjust = if (r$Q_star > (x_min + x_max) / 2) 1.06 else -0.06,
                 color = "#0e6251", size = 3.3, fontface = "bold") +
        theme_minimal() +
        labs(title = "Normal Demand Distribution & Optimal Order-Up-To Quantity Q*",
             x = "Period Demand", y = "Probability Density")

      if (r$u > 0 && r$u >= x_min && r$u <= x_max) {
        p <- p +
          geom_vline(xintercept = r$u, linetype = "solid", color = "#e67e22", linewidth = 0.9) +
          annotate("text", x = r$u, y = max(df$y) * 0.50,
                   label = sprintf("u = %g", r$u), hjust = -0.1, color = "#d35400", fontface = "bold", size = 3.2)
      }
      p
    })

    output$nv_pmf_plot <- renderPlot({
      r <- nv_res()
      df <- r$table
      ggplot(df, aes(x = factor(Demand), y = Prob, fill = Status == "OPTIMAL Q*")) +
        geom_col(width = 0.65, show.legend = FALSE) +
        geom_text(aes(label = sprintf("%.2f", Prob)), vjust = -0.35, size = 3.2) +
        scale_fill_manual(values = c("TRUE" = "#16a085", "FALSE" = "#7f8c8d")) +
        expand_limits(y = max(df$Prob) * 1.18) +
        theme_minimal() +
        labs(title = "Discrete Demand PMF (Green = Q*)", x = "Demand", y = "Probability")
    })

    output$nv_cdf_plot <- renderPlot({
      r <- nv_res()
      df <- r$table
      ggplot(df, aes(x = Demand, y = CDF)) +
        geom_step(color = "#2c3e50", linewidth = 1.1) +
        geom_point(aes(color = Status == "OPTIMAL Q*"), size = 3.5, show.legend = FALSE) +
        geom_hline(yintercept = r$cr, linetype = "dashed", color = "#e74c3c", linewidth = 0.9) +
        annotate("text", x = min(df$Demand), y = r$cr,
                 label = sprintf("CR = %.3f", r$cr), hjust = 0, vjust = -0.6, color = "#c0392b", fontface = "bold", size = 3.2) +
        scale_color_manual(values = c("TRUE" = "#16a085", "FALSE" = "#2c3e50")) +
        scale_y_continuous(limits = c(0, 1.05)) +
        theme_minimal() +
        labs(title = sprintf("CDF F(D) vs. Critical Ratio (Q* = %d)", r$Q_star), x = "Demand", y = "Cumulative Probability F(D)")
    })

    output$nv_disc_table <- renderTable({
      df <- nv_res()$table
      colnames(df) <- c("Demand (Q)", "Probability", "CDF F(Q)", "Exp. Overage", "Exp. Shortage",
                        "Exp. Over+Under Cost", "Exp. Profit", "Status")
      df
    }, digits = 3, rownames = FALSE)

    output$nv_dl_csv <- downloadHandler(
      filename = function() paste0("newsvendor_policy_", Sys.Date(), ".csv"),
      content = function(file) utils::write.csv(nv_export_df(), file, row.names = FALSE)
    )
    output$nv_dl_xlsx <- downloadHandler(
      filename = function() paste0("newsvendor_policy_", Sys.Date(), ".xlsx"),
      content = function(file) inv_write_xlsx(nv_export_df(), file)
    )
  })
}

# ==============================================================================
# CONVENIENCE WRAPPER FOR app.R COMMON MENU
# ==============================================================================
inventory_planning_menu_ui <- function(id) {
  ns <- NS(id)
  navbarMenu(
    "Inventory Planning",
    tabPanel("ABC Analysis", inv_abc_ui(ns("abc"))),
    tabPanel("EOQ & Reorder Point", inv_eoq_ui(ns("eoq"))),
    tabPanel("Production Lot Size (EPQ)", inv_epq_ui(ns("epq"))),
    tabPanel("All-Units Quantity Discount", inv_discount_ui(ns("discount"))),
    tabPanel("Single Period (Newsvendor)", inv_newsvendor_ui(ns("newsvendor")))
  )
}

inventory_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    inv_abc_server("abc")
    inv_eoq_server("eoq")
    inv_epq_server("epq")
    inv_discount_server("discount")
    inv_newsvendor_server("newsvendor")
  })
}
