# R/mod_facility_location.R
# General-purpose Facility Location module
library(shiny)
library(ggplot2)

# ==============================================================================
# SHARED HELPERS
# ==============================================================================
loc_split_line <- function(line) {
  trimws(unlist(strsplit(line, "[,;\t]+")))
}

loc_nonempty_lines <- function(txt) {
  lines <- trimws(unlist(strsplit(txt, "\n")))
  lines[lines != ""]
}

loc_parse_points <- function(txt) {
  lines <- loc_nonempty_lines(txt)
  validate(need(length(lines) >= 1, "Enter at least one valid point: Name, X, Y, Load/Weight."))
  rows <- lapply(seq_along(lines), function(idx) {
    parts <- loc_split_line(lines[idx])
    validate(need(
      length(parts) == 4,
      sprintf("Line %d must have 4 values: Name, X, Y, Load/Weight.", idx)
    ))
    x <- suppressWarnings(as.numeric(parts[2]))
    y <- suppressWarnings(as.numeric(parts[3]))
    w <- suppressWarnings(as.numeric(parts[4]))
    validate(need(
      !any(is.na(c(x, y, w))),
      sprintf("Line %d contains non-numeric X, Y, or Load/Weight values.", idx)
    ))
    validate(need(w >= 0, sprintf("Line %d Load/Weight must be non-negative.", idx)))
    data.frame(Name = parts[1], X = x, Y = y, Weight = w, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

loc_parse_candidates <- function(txt) {
  lines <- loc_nonempty_lines(txt)
  if (length(lines) == 0) return(NULL)
  rows <- lapply(seq_along(lines), function(idx) {
    parts <- loc_split_line(lines[idx])
    validate(need(
      length(parts) == 3,
      sprintf("Candidate line %d must have 3 values: Name, X, Y.", idx)
    ))
    x <- suppressWarnings(as.numeric(parts[2]))
    y <- suppressWarnings(as.numeric(parts[3]))
    validate(need(
      !any(is.na(c(x, y))),
      sprintf("Candidate line %d contains non-numeric coordinates.", idx)
    ))
    data.frame(Name = parts[1], X = x, Y = y, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# ==============================================================================
# SUB-MODULE 1: WEIGHTED FACTOR RATING & LOCATIONAL BREAK-EVEN ANALYSIS
# ==============================================================================
loc_wf_be_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel(
      "Weighted Factor Rating",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Weighted Factor Inputs"),
          textInput(
            ns("wf_sites"), "Candidate Sites:",
            value = "", placeholder = "e.g., Site A, Site B, Site C"
          ),
          textAreaInput(
            ns("wf_data"), "Factors (Factor, Weight, Score1, Score2, ...):",
            value = "", rows = 6,
            placeholder = "Factor 1, 0.4, 8, 6, 9\nFactor 2, 0.6, 5, 9, 7"
          ),
          helpText("Weights typically sum to 1 or 100. Comma-, semicolon-, or tab-separated values are accepted.")
        ),
        mainPanel(
          h4("Weighted Score Calculation Table"),
          uiOutput(ns("wf_weight_note")),
          tableOutput(ns("wf_table")),
          hr(),
          h4("Site Ranking"),
          fluidRow(
            column(6, tableOutput(ns("wf_rank_table"))),
            column(6, plotOutput(ns("wf_plot"), height = "280px"))
          )
        )
      )
    ),
    tabPanel(
      "Locational Break-Even",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Break-Even Inputs"),
          textAreaInput(
            ns("be_data"), "Sites (Site, Fixed Cost F, Variable Cost v):",
            value = "", rows = 5,
            placeholder = "Site A, 30000, 75\nSite B, 60000, 45\nSite C, 110000, 25"
          ),
          numericInput(ns("be_q"), "Expected Annual Volume (Q):", value = 1000, min = 0, step = 100),
          numericInput(ns("be_price"), "Unit Selling Price (optional, 0 to omit profit):", value = 0, min = 0, step = 5)
        ),
        mainPanel(
          h4("Cost & Profit at Expected Volume"),
          tableOutput(ns("be_eval_table")),
          hr(),
          h4("Total Annual Cost Lines & Crossovers"),
          plotOutput(ns("be_plot"), height = "340px"),
          hr(),
          fluidRow(
            column(6, h4("Optimal Volume Ranges"), tableOutput(ns("be_ranges_table"))),
            column(6, h4("All Pairwise Crossovers"), tableOutput(ns("be_cross_table")))
          )
        )
      )
    )
  )
}

loc_wf_be_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    wf_res <- reactive({
      validate(need(
        nzchar(trimws(input$wf_sites)) && nzchar(trimws(input$wf_data)),
        "Enter candidate sites and factor ratings to calculate weighted scores."
      ))
      sites <- trimws(unlist(strsplit(input$wf_sites, "[,;\t]+")))
      sites <- sites[sites != ""]
      n_sites <- length(sites)
      validate(need(n_sites >= 1, "Enter at least 1 candidate site."))
      
      lines <- loc_nonempty_lines(input$wf_data)
      validate(need(length(lines) >= 1, "Enter at least 1 location factor."))
      
      factors <- character(length(lines))
      weights <- numeric(length(lines))
      scores <- matrix(NA_real_, nrow = length(lines), ncol = n_sites)
      
      for (i in seq_along(lines)) {
        parts <- loc_split_line(lines[i])
        validate(need(
          length(parts) == n_sites + 2,
          sprintf("Factor row %d must have %d entries (Factor, Weight, %d scores).", i, n_sites + 2, n_sites)
        ))
        factors[i] <- parts[1]
        weights[i] <- suppressWarnings(as.numeric(parts[2]))
        row_scores <- suppressWarnings(as.numeric(parts[3:(n_sites + 2)]))
        validate(need(
          !is.na(weights[i]) && !any(is.na(row_scores)),
          sprintf("Non-numeric weight or score in row %d.", i)
        ))
        scores[i, ] <- row_scores
      }
      
      ws_mat <- scores * weights
      totals <- colSums(ws_mat)
      
      detail_df <- data.frame(Factor = factors, Weight = weights, stringsAsFactors = FALSE)
      for (j in seq_len(n_sites)) {
        detail_df[[paste0(sites[j], " (Score)")]] <- scores[, j]
        detail_df[[paste0(sites[j], " (W x S)")]] <- round(ws_mat[, j], 3)
      }
      total_row <- data.frame(Factor = "TOTAL", Weight = sum(weights), stringsAsFactors = FALSE)
      for (j in seq_len(n_sites)) {
        total_row[[paste0(sites[j], " (Score)")]] <- NA_real_
        total_row[[paste0(sites[j], " (W x S)")]] <- round(totals[j], 3)
      }
      detail_df <- rbind(detail_df, total_row)
      
      rank_df <- data.frame(Site = sites, Weighted_Score = round(totals, 3), stringsAsFactors = FALSE)
      rank_df <- rank_df[order(-rank_df$Weighted_Score), , drop = FALSE]
      rank_df$Rank <- seq_len(nrow(rank_df))
      rank_df <- rank_df[, c("Rank", "Site", "Weighted_Score"), drop = FALSE]
      rank_df$Note <- ifelse(abs(rank_df$Weighted_Score - max(rank_df$Weighted_Score)) < 1e-9, "Preferred Site", "")
      
      list(detail_df = detail_df, rank_df = rank_df, weight_sum = sum(weights))
    })
    
    output$wf_weight_note <- renderUI({
      ws <- wf_res()$weight_sum
      if (abs(ws - 1) > 1e-4 && abs(ws - 100) > 1e-2) {
        tags$div(
          class = "alert alert-warning",
          style = "padding:6px 10px; font-size:0.86rem;",
          sprintf("Note: Factor weights currently sum to %.3f (typically 1.00 or 100).", ws)
        )
      }
    })
    output$wf_table <- renderTable({ wf_res()$detail_df }, digits = 2, na = "", rownames = FALSE)
    output$wf_rank_table <- renderTable({ wf_res()$rank_df }, digits = 2, rownames = FALSE)
    output$wf_plot <- renderPlot({
      df <- wf_res()$rank_df
      ggplot(df, aes(x = reorder(Site, Weighted_Score), y = Weighted_Score, fill = Note == "Preferred Site")) +
        geom_col(show.legend = FALSE, width = 0.6) +
        geom_text(aes(label = sprintf("%.2f", Weighted_Score)), hjust = -0.15, fontface = "bold") +
        scale_fill_manual(values = c("TRUE" = "#1abc9c", "FALSE" = "#7f8c8d")) +
        coord_flip() +
        expand_limits(y = max(df$Weighted_Score, 0) * 1.18) +
        theme_minimal() +
        labs(x = "", y = "Weighted Score", title = "Weighted Score Comparison")
    })
    
    # Break-Even
    be_res <- reactive({
      validate(need(nzchar(trimws(input$be_data)), "Enter at least 2 sites (Site, Fixed Cost, Variable Cost)."))
      lines <- loc_nonempty_lines(input$be_data)
      validate(need(length(lines) >= 2, "Enter at least 2 sites for break-even analysis."))
      
      rows <- lapply(seq_along(lines), function(idx) {
        parts <- loc_split_line(lines[idx])
        validate(need(length(parts) == 3, sprintf("Line %d must be: Site, Fixed_Cost, Variable_Cost", idx)))
        f_val <- suppressWarnings(as.numeric(parts[2]))
        v_val <- suppressWarnings(as.numeric(parts[3]))
        validate(need(!is.na(f_val) && !is.na(v_val), sprintf("Non-numeric cost on line %d.", idx)))
        data.frame(Site = parts[1], F = f_val, v = v_val, stringsAsFactors = FALSE)
      })
      sites_df <- do.call(rbind, rows)
      n <- nrow(sites_df)
      Q_eval <- if (is.na(input$be_q)) 0 else input$be_q
      price <- if (is.na(input$be_price)) 0 else input$be_price
      
      tc_eval <- sites_df$F + sites_df$v * Q_eval
      eval_df <- data.frame(
        Site = sites_df$Site,
        Fixed_Cost = sites_df$F,
        Variable_Cost = sites_df$v,
        Total_Cost_at_Q = tc_eval,
        stringsAsFactors = FALSE
      )
      if (price > 0) {
        eval_df$Profit_at_Q <- price * Q_eval - tc_eval
      }
      min_tc <- min(tc_eval)
      eval_df$Status <- ifelse(abs(tc_eval - min_tc) < 1e-6, "Best (Lowest Cost)", "")
      
      cross_list <- list()
      k <- 1
      for (i in 1:(n - 1)) {
        for (j in (i + 1):n) {
          if (abs(sites_df$v[i] - sites_df$v[j]) > 1e-12) {
            qc <- (sites_df$F[j] - sites_df$F[i]) / (sites_df$v[i] - sites_df$v[j])
            if (qc > 0) {
              tc_c <- sites_df$F[i] + sites_df$v[i] * qc
              cross_list[[k]] <- data.frame(
                Pair = paste0(sites_df$Site[i], " vs ", sites_df$Site[j]),
                Crossover_Q = round(qc, 2),
                Total_Cost = round(tc_c, 2),
                stringsAsFactors = FALSE
              )
              k <- k + 1
            }
          }
        }
      }
      cross_df <- if (length(cross_list) > 0) do.call(rbind, cross_list) else {
        data.frame(Pair = "No positive crossovers", Crossover_Q = NA_real_, Total_Cost = NA_real_, stringsAsFactors = FALSE)
      }
      
      pos_q <- if (length(cross_list) > 0) sort(unique(cross_df$Crossover_Q)) else numeric(0)
      q_max_plot <- max(Q_eval * 1.5, ifelse(length(pos_q) > 0, max(pos_q) * 1.25, 1000), 100)
      breaks <- sort(unique(c(0, pos_q, q_max_plot)))
      
      raw_ranges <- list()
      for (b in seq_len(length(breaks) - 1)) {
        a <- breaks[b]
        c_end <- breaks[b + 1]
        mid <- (a + c_end) / 2
        costs <- sites_df$F + sites_df$v * mid
        best_site <- sites_df$Site[which.min(costs)]
        raw_ranges[[b]] <- list(from = a, to = c_end, site = best_site)
      }
      merged <- list(raw_ranges[[1]])
      if (length(raw_ranges) > 1) {
        for (b in 2:length(raw_ranges)) {
          if (raw_ranges[[b]]$site == merged[[length(merged)]]$site) {
            merged[[length(merged)]]$to <- raw_ranges[[b]]$to
          } else {
            merged[[length(merged) + 1]] <- raw_ranges[[b]]
          }
        }
      }
      ranges_df <- do.call(rbind, lapply(seq_along(merged), function(idx) {
        r <- merged[[idx]]
        rng_label <- if (idx == length(merged)) {
          sprintf("Q > %.0f", r$from)
        } else {
          sprintf("%.0f <= Q <= %.0f", r$from, r$to)
        }
        data.frame(Volume_Range = rng_label, Best_Site = r$site, stringsAsFactors = FALSE)
      }))
      active_cross <- if (length(merged) > 1) {
        sapply(seq_len(length(merged) - 1), function(idx) merged[[idx]]$to)
      } else {
        numeric(0)
      }
      
      list(sites_df = sites_df, eval_df = eval_df, cross_df = cross_df, ranges_df = ranges_df,
           active_cross = active_cross, q_max_plot = q_max_plot, Q_eval = Q_eval, best_tc = min_tc)
    })
    
    output$be_eval_table <- renderTable({ be_res()$eval_df }, digits = 2, rownames = FALSE)
    output$be_ranges_table <- renderTable({ be_res()$ranges_df }, rownames = FALSE)
    output$be_cross_table <- renderTable({ be_res()$cross_df }, digits = 2, na = "—", rownames = FALSE)
    output$be_plot <- renderPlot({
      res <- be_res()
      q_seq <- seq(0, res$q_max_plot, length.out = 200)
      grid_df <- do.call(rbind, lapply(seq_len(nrow(res$sites_df)), function(i) {
        data.frame(Q = q_seq, Site = res$sites_df$Site[i], TC = res$sites_df$F[i] + res$sites_df$v[i] * q_seq)
      }))
      pt_df <- data.frame(
        Q = res$Q_eval, TC = res$best_tc,
        lbl = sprintf("Q = %s\nTC = %s", format(res$Q_eval, big.mark = ","), format(round(res$best_tc, 0), big.mark = ","))
      )
      p <- ggplot(grid_df, aes(x = Q, y = TC, color = Site)) +
        geom_line(linewidth = 1.1) +
        geom_point(data = pt_df, aes(x = Q, y = TC), color = "black", size = 3.5, inherit.aes = FALSE) +
        geom_text(data = pt_df, aes(x = Q, y = TC, label = lbl), vjust = 1.35, size = 3.4, fontface = "bold", color = "black", inherit.aes = FALSE) +
        theme_minimal() +
        labs(x = "Annual Volume (Q)", y = "Total Annual Cost", title = "Locational Break-Even Chart", color = "Site")
      
      if (length(res$active_cross) > 0) {
        cross_lines <- data.frame(xc = res$active_cross, ytop = max(grid_df$TC) * 0.98, lbl = sprintf("Q=%.0f", res$active_cross))
        p <- p +
          geom_vline(data = cross_lines, aes(xintercept = xc), linetype = "dashed", color = "gray45") +
          geom_text(data = cross_lines, aes(x = xc, y = ytop, label = lbl), hjust = -0.1, size = 3.2, color = "gray30", inherit.aes = FALSE)
      }
      p
    })
  })
}

# ==============================================================================
# SUB-MODULE 2: LOAD-DISTANCE & CENTRE OF GRAVITY
# ==============================================================================
loc_ld_cog_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Load-Distance & COG Inputs"),
      radioButtons(
        ns("ld_metric"), "Distance Metric:",
        choices = c("Rectilinear (|x-a| + |y-b|)" = "rectilinear",
                    "Euclidean (Straight-line)" = "euclidean")
      ),
      textAreaInput(
        ns("ld_existing"), "Existing Points (Name, X, Y, Load):",
        value = "", rows = 7,
        placeholder = "City A, 10, 5, 20\nCity B, 14, 12, 35\nCity C, 6, 9, 15"
      ),
      textAreaInput(
        ns("ld_candidates"), "Custom Candidate Sites (Name, X, Y — leave blank to evaluate existing points):",
        value = "", rows = 3,
        placeholder = "Site 1, 11, 8\nSite 2, 12, 10"
      ),
      helpText("Comma-, semicolon-, or tab-separated values are accepted.")
    ),
    mainPanel(
      h4("Centre of Gravity (COG) Result"),
      fluidRow(
        column(6, tableOutput(ns("cog_summary_table"))),
        column(6, tableOutput(ns("ld_best_table")))
      ),
      hr(),
      plotOutput(ns("ld_map_plot"), height = "340px"),
      hr(),
      h4("Load-Distance (ld) Scores for Candidate Sites"),
      tableOutput(ns("ld_scores_table")),
      hr(),
      h4("Centre of Gravity Calculation Table"),
      tableOutput(ns("cog_detail_table"))
    )
  )
}

loc_ld_cog_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ld_res <- reactive({
      validate(need(nzchar(trimws(input$ld_existing)), "Enter existing points (Name, X, Y, Load) to calculate COG and load-distance scores."))
      pts <- loc_parse_points(input$ld_existing)
      tot_l <- sum(pts$Weight)
      validate(need(tot_l > 0, "Total load must be greater than 0."))
      
      cands <- loc_parse_candidates(input$ld_candidates)
      if (is.null(cands)) {
        cands <- pts[, c("Name", "X", "Y"), drop = FALSE]
      }
      
      calc_dist <- function(x1, y1, x2, y2) {
        if (input$ld_metric == "rectilinear") {
          abs(x1 - x2) + abs(y1 - y2)
        } else {
          sqrt((x1 - x2)^2 + (y1 - y2)^2)
        }
      }
      
      pts$lx <- pts$Weight * pts$X
      pts$ly <- pts$Weight * pts$Y
      cog_x <- sum(pts$lx) / tot_l
      cog_y <- sum(pts$ly) / tot_l
      ld_at_cog <- sum(pts$Weight * calc_dist(cog_x, cog_y, pts$X, pts$Y))
      
      n_c <- nrow(cands)
      n_p <- nrow(pts)
      ld_totals <- numeric(n_c)
      ld_mat <- matrix(0, nrow = n_c, ncol = n_p)
      for (i in seq_len(n_c)) {
        for (j in seq_len(n_p)) {
          ld_mat[i, j] <- pts$Weight[j] * calc_dist(cands$X[i], cands$Y[i], pts$X[j], pts$Y[j])
        }
        ld_totals[i] <- sum(ld_mat[i, ])
      }
      
      ld_df <- data.frame(Candidate = cands$Name, X = cands$X, Y = cands$Y, stringsAsFactors = FALSE)
      for (j in seq_len(n_p)) {
        ld_df[[pts$Name[j]]] <- round(ld_mat[, j], 2)
      }
      ld_df$Total_ld <- round(ld_totals, 2)
      ld_df <- ld_df[order(ld_df$Total_ld), , drop = FALSE]
      ld_df$Rank <- seq_len(nrow(ld_df))
      
      cog_detail <- rbind(
        data.frame(Point = pts$Name, Load = pts$Weight, X = pts$X, Y = pts$Y,
                   l_times_x = round(pts$lx, 2), l_times_y = round(pts$ly, 2), stringsAsFactors = FALSE),
        data.frame(Point = "TOTAL", Load = tot_l, X = NA_real_, Y = NA_real_,
                   l_times_x = round(sum(pts$lx), 2), l_times_y = round(sum(pts$ly), 2), stringsAsFactors = FALSE)
      )
      
      list(pts = pts, ld_df = ld_df, cog_x = cog_x, cog_y = cog_y,
           ld_at_cog = ld_at_cog, cog_detail = cog_detail, best_cand = ld_df[1, , drop = FALSE])
    })
    
    output$cog_summary_table <- renderTable({
      r <- ld_res()
      data.frame(
        Metric = c("COG x*", "COG y*", paste0("ld Score at COG (", input$ld_metric, ")")),
        Value = c(round(r$cog_x, 2), round(r$cog_y, 2), round(r$ld_at_cog, 2)),
        stringsAsFactors = FALSE
      )
    }, digits = 2, rownames = FALSE)
    
    output$ld_best_table <- renderTable({
      b <- ld_res()$best_cand
      data.frame(
        Metric = c("Best Candidate Site", "Coordinates (X, Y)", "Lowest ld Score"),
        Value = c(b$Candidate, sprintf("(%.2f, %.2f)", b$X, b$Y), sprintf("%.2f", b$Total_ld)),
        stringsAsFactors = FALSE
      )
    }, rownames = FALSE)
    
    output$ld_scores_table <- renderTable({ ld_res()$ld_df }, digits = 2, rownames = FALSE)
    output$cog_detail_table <- renderTable({ ld_res()$cog_detail }, digits = 2, na = "", rownames = FALSE)
    
    output$ld_map_plot <- renderPlot({
      r <- ld_res()
      best_df <- data.frame(X = r$best_cand$X, Y = r$best_cand$Y)
      cog_df <- data.frame(X = r$cog_x, Y = r$cog_y, lbl = sprintf("COG (%.2f, %.2f)", r$cog_x, r$cog_y))
      ggplot() +
        geom_point(data = r$pts, aes(x = X, y = Y, size = Weight), color = "#2980b9", alpha = 0.75) +
        geom_text(data = r$pts, aes(x = X, y = Y, label = paste0(Name, " (", Weight, ")")), vjust = -1.2, size = 3.3) +
        geom_point(data = best_df, aes(x = X, y = Y), color = "#f39c12", size = 6, shape = 1, stroke = 1.8) +
        geom_point(data = cog_df, aes(x = X, y = Y), color = "#c0392b", size = 5, shape = 8, stroke = 1.4) +
        geom_text(data = cog_df, aes(x = X, y = Y, label = lbl), vjust = 1.8, color = "#c0392b", fontface = "bold", size = 3.5) +
        scale_size_continuous(range = c(3, 10)) +
        theme_minimal() +
        labs(x = "X", y = "Y", size = "Load",
             title = "Existing Points, Best Candidate (Orange Ring) & Centre of Gravity (Red Star)")
    })
  })
}

# ==============================================================================
# SUB-MODULE 3: SINGLE NEW FACILITY (MINISUM, MINIMAX, GRAVITY & WEISZFELD)
# ==============================================================================
loc_single_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Single New Facility Inputs"),
      textAreaInput(
        ns("s_points"), "Existing Facilities (Name, X, Y, Weight):",
        value = "", rows = 8,
        placeholder = "F1, 2, 4, 15\nF2, 8, 10, 25\nF3, 6, 3, 10"
      ),
      numericInput(ns("w_tol"), "Weiszfeld Convergence Tolerance:", value = 1e-4, min = 1e-8, step = 1e-4),
      numericInput(ns("w_max_iter"), "Weiszfeld Max Iterations:", value = 50, min = 5, max = 500, step = 5),
      helpText("Comma-, semicolon-, or tab-separated values are accepted.")
    ),
    mainPanel(
      h4("Comparison of Single-Facility Models"),
      tableOutput(ns("s_summary_table")),
      plotOutput(ns("s_compare_plot"), height = "350px"),
      hr(),
      tabsetPanel(
        tabPanel(
          "Rectilinear Minisum (Median Rule)",
          br(),
          p(textOutput(ns("med_summary_text"))),
          fluidRow(
            column(6, h5("Sorted by X (Cumulative Weights)"), tableOutput(ns("med_x_table"))),
            column(6, h5("Sorted by Y (Cumulative Weights)"), tableOutput(ns("med_y_table")))
          )
        ),
        tabPanel(
          "Euclidean Minisum (Weiszfeld)",
          br(),
          p(textOutput(ns("weisz_status_text"))),
          plotOutput(ns("weisz_conv_plot"), height = "260px"),
          h5("Iteration Log (Starting from Gravity Solution)"),
          tableOutput(ns("weisz_iter_table"))
        ),
        tabPanel(
          "Rectilinear Minimax",
          br(),
          tableOutput(ns("minimax_params_table")),
          tableOutput(ns("minimax_points_table"))
        )
      )
    )
  )
}

loc_single_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    s_res <- reactive({
      validate(need(nzchar(trimws(input$s_points)), "Enter existing facilities (Name, X, Y, Weight) to solve single-facility location models."))
      pts <- loc_parse_points(input$s_points)
      W <- sum(pts$Weight)
      validate(need(W > 0, "Total weight must be positive."))
      half_W <- W / 2
      
      # 1. RECTILINEAR MINISUM (Weighted Median Rule)
      ord_x <- order(pts$X)
      tx <- data.frame(
        Facility = pts$Name[ord_x], X = pts$X[ord_x], Weight = pts$Weight[ord_x],
        Cum_Weight = cumsum(pts$Weight[ord_x]), stringsAsFactors = FALSE
      )
      agg_x <- aggregate(Weight ~ X, data = tx, FUN = sum)
      agg_x <- agg_x[order(agg_x$X), , drop = FALSE]
      agg_x$Cum <- cumsum(agg_x$Weight)
      idx_x <- which(agg_x$Cum >= half_W)[1]
      if (abs(agg_x$Cum[idx_x] - half_W) < 1e-12 && idx_x < nrow(agg_x)) {
        x_star <- agg_x$X[idx_x]
        x_label <- sprintf("[%.2f, %.2f] (tie interval)", agg_x$X[idx_x], agg_x$X[idx_x + 1])
      } else {
        x_star <- agg_x$X[idx_x]
        x_label <- sprintf("%.2f", x_star)
      }
      tx$Reached_Half <- ifelse(tx$Cum_Weight >= half_W & c(0, head(tx$Cum_Weight, -1)) < half_W, "<-- Median (W/2)", "")
      
      ord_y <- order(pts$Y)
      ty <- data.frame(
        Facility = pts$Name[ord_y], Y = pts$Y[ord_y], Weight = pts$Weight[ord_y],
        Cum_Weight = cumsum(pts$Weight[ord_y]), stringsAsFactors = FALSE
      )
      agg_y <- aggregate(Weight ~ Y, data = ty, FUN = sum)
      agg_y <- agg_y[order(agg_y$Y), , drop = FALSE]
      agg_y$Cum <- cumsum(agg_y$Weight)
      idx_y <- which(agg_y$Cum >= half_W)[1]
      if (abs(agg_y$Cum[idx_y] - half_W) < 1e-12 && idx_y < nrow(agg_y)) {
        y_star <- agg_y$Y[idx_y]
        y_label <- sprintf("[%.2f, %.2f] (tie interval)", agg_y$Y[idx_y], agg_y$Y[idx_y + 1])
      } else {
        y_star <- agg_y$Y[idx_y]
        y_label <- sprintf("%.2f", y_star)
      }
      ty$Reached_Half <- ifelse(ty$Cum_Weight >= half_W & c(0, head(ty$Cum_Weight, -1)) < half_W, "<-- Median (W/2)", "")
      rect_cost <- sum(pts$Weight * (abs(x_star - pts$X) + abs(y_star - pts$Y)))
      
      # 2. RECTILINEAR MINIMAX
      a_plus_b <- pts$X + pts$Y
      neg_a_plus_b <- -pts$X + pts$Y
      c1 <- min(a_plus_b); c2 <- max(a_plus_b)
      c3 <- min(neg_a_plus_b); c4 <- max(neg_a_plus_b)
      c5 <- max(c2 - c1, c4 - c3)
      mm_x1 <- (c1 - c3) / 2; mm_y1 <- (c1 + c3 + c5) / 2
      mm_x2 <- (c2 - c4) / 2; mm_y2 <- (c2 + c4 - c5) / 2
      mm_val <- c5 / 2
      
      minimax_pts_df <- data.frame(
        Facility = pts$Name, a = pts$X, b = pts$Y,
        `a + b` = a_plus_b, `-a + b` = neg_a_plus_b,
        check.names = FALSE, stringsAsFactors = FALSE
      )
      minimax_params_df <- data.frame(
        Parameter = c("c1 = min(a+b)", "c2 = max(a+b)", "c3 = min(-a+b)", "c4 = max(-a+b)",
                      "c5 = max(c2-c1, c4-c3)", "Optimal Max Distance (c5/2)",
                      "Segment Endpoint 1 (x1, y1)", "Segment Endpoint 2 (x2, y2)"),
        Value = c(sprintf("%.2f", c1), sprintf("%.2f", c2), sprintf("%.2f", c3), sprintf("%.2f", c4),
                  sprintf("%.2f", c5), sprintf("%.2f", mm_val),
                  sprintf("(%.2f, %.2f)", mm_x1, mm_y1), sprintf("(%.2f, %.2f)", mm_x2, mm_y2)),
        stringsAsFactors = FALSE
      )
      
      # 3. GRAVITY (Squared Euclidean) & 4. EUCLIDEAN MINISUM (Weiszfeld)
      gx <- sum(pts$Weight * pts$X) / W
      gy <- sum(pts$Weight * pts$Y) / W
      tol <- max(if (is.na(input$w_tol)) 1e-4 else input$w_tol, 1e-10)
      max_it <- if (is.na(input$w_max_iter)) 50 else input$w_max_iter
      
      eucl_cost <- function(x, y) sum(pts$Weight * sqrt((x - pts$X)^2 + (y - pts$Y)^2))
      xk <- gx; yk <- gy
      c0 <- eucl_cost(xk, yk)
      
      logs <- list(data.frame(Iter = 0, X = round(xk, 4), Y = round(yk, 4),
                              Weighted_Euclidean_Dist = round(c0, 4), Step_Change = NA_real_))
      status_msg <- sprintf("Reached maximum iterations (%d).", max_it)
      
      for (it in seq_len(max_it)) {
        dists <- sqrt((xk - pts$X)^2 + (yk - pts$Y)^2)
        if (any(dists < 1e-10)) {
          k_hit <- which.min(dists)
          other_idx <- which(dists >= 1e-10)
          if (length(other_idx) == 0) {
            status_msg <- sprintf("Optimal at '%s' (all facilities share these coordinates).", pts$Name[k_hit])
          } else {
            rx <- sum(pts$Weight[other_idx] * (xk - pts$X[other_idx]) / dists[other_idx])
            ry <- sum(pts$Weight[other_idx] * (yk - pts$Y[other_idx]) / dists[other_idx])
            R_norm <- sqrt(rx^2 + ry^2)
            if (R_norm <= pts$Weight[k_hit] + 1e-10) {
              status_msg <- sprintf("Stopped at iteration %d: '%s' satisfies the optimality condition (R = %.4f <= w = %.4f).",
                                    it - 1, pts$Name[k_hit], R_norm, pts$Weight[k_hit])
            } else {
              status_msg <- sprintf("Stopped at iteration %d: iterate landed on '%s' (R = %.4f > w = %.4f; vertex is not optimal).",
                                    it - 1, pts$Name[k_hit], R_norm, pts$Weight[k_hit])
            }
          }
          break
        }
        g <- pts$Weight / dists
        xn <- sum(g * pts$X) / sum(g)
        yn <- sum(g * pts$Y) / sum(g)
        step_d <- sqrt((xn - xk)^2 + (yn - yk)^2)
        cn <- eucl_cost(xn, yn)
        
        logs[[it + 1]] <- data.frame(Iter = it, X = round(xn, 4), Y = round(yn, 4),
                                     Weighted_Euclidean_Dist = round(cn, 4), Step_Change = round(step_d, 6))
        xk <- xn; yk <- yn
        if (step_d < tol) {
          status_msg <- sprintf("Converged at iteration %d (step change < %.1e).", it, tol)
          break
        }
      }
      iter_df <- do.call(rbind, logs)
      weisz_cost <- tail(iter_df$Weighted_Euclidean_Dist, 1)
      
      summary_df <- data.frame(
        Model = c("Rectilinear Minisum (Median)", "Rectilinear Minimax",
                  "Gravity (Squared Euclidean)", "Euclidean Minisum (Weiszfeld)"),
        Optimal_Location = c(
          sprintf("(%s, %s)", x_label, y_label),
          sprintf("Segment (%.2f, %.2f) to (%.2f, %.2f)", mm_x1, mm_y1, mm_x2, mm_y2),
          sprintf("(%.2f, %.2f)", gx, gy),
          sprintf("(%.2f, %.2f)", xk, yk)
        ),
        Objective_Value = c(
          sprintf("Total weighted rect. dist = %.2f", rect_cost),
          sprintf("Max rect. dist = %.2f", mm_val),
          sprintf("Start for Weiszfeld (Eucl. dist = %.2f)", c0),
          sprintf("Total weighted Eucl. dist = %.2f", weisz_cost)
        ),
        stringsAsFactors = FALSE
      )
      
      list(
        pts = pts, W = W, half_W = half_W, tx = tx, ty = ty,
        x_star = x_star, y_star = y_star, x_label = x_label, y_label = y_label, rect_cost = rect_cost,
        mm_x1 = mm_x1, mm_y1 = mm_y1, mm_x2 = mm_x2, mm_y2 = mm_y2,
        minimax_pts_df = minimax_pts_df, minimax_params_df = minimax_params_df,
        gx = gx, gy = gy, wx = xk, wy = yk,
        iter_df = iter_df, status_msg = status_msg, summary_df = summary_df
      )
    })
    
    output$s_summary_table <- renderTable({ s_res()$summary_df }, rownames = FALSE)
    output$med_summary_text <- renderText({
      r <- s_res()
      sprintf("Total Weight W = %.2f | Half Weight (W/2) = %.2f | Optimal Rectilinear Location: (%s, %s) | Total Weighted Distance = %.2f",
              r$W, r$half_W, r$x_label, r$y_label, r$rect_cost)
    })
    output$med_x_table <- renderTable({ s_res()$tx }, digits = 2, rownames = FALSE)
    output$med_y_table <- renderTable({ s_res()$ty }, digits = 2, rownames = FALSE)
    output$weisz_status_text <- renderText({ s_res()$status_msg })
    output$weisz_iter_table <- renderTable({ s_res()$iter_df }, digits = 4, na = "", rownames = FALSE)
    output$minimax_params_table <- renderTable({ s_res()$minimax_params_df }, rownames = FALSE)
    output$minimax_points_table <- renderTable({ s_res()$minimax_pts_df }, digits = 2, rownames = FALSE)
    
    output$weisz_conv_plot <- renderPlot({
      df <- s_res()$iter_df
      p <- ggplot(df, aes(x = X, y = Y))
      if (nrow(df) > 1) {
        p <- p + geom_path(color = "#16a085", linewidth = 0.9)
      }
      p +
        geom_point(color = "#16a085", size = 2.5) +
        geom_point(data = df[1, , drop = FALSE], aes(x = X, y = Y), color = "#e67e22", size = 4.5, shape = 18) +
        geom_point(data = df[nrow(df), , drop = FALSE], aes(x = X, y = Y), color = "#c0392b", size = 4.5, shape = 3, stroke = 1.5) +
        theme_minimal() +
        labs(title = "Weiszfeld Iteration Path (Orange Diamond = Gravity Start, Red Cross = Final)", x = "X", y = "Y")
    })
    
    output$s_compare_plot <- renderPlot({
      r <- s_res()
      seg_df <- data.frame(x1 = r$mm_x1, y1 = r$mm_y1, x2 = r$mm_x2, y2 = r$mm_y2, Model = "Minimax Segment")
      pts_opt <- data.frame(
        X = c(r$x_star, r$gx, r$wx),
        Y = c(r$y_star, r$gy, r$wy),
        Model = c("Rectilinear Minisum", "Gravity (Sq. Eucl.)", "Euclidean (Weiszfeld)")
      )
      ggplot() +
        geom_point(data = r$pts, aes(x = X, y = Y, size = Weight), color = "#2980b9", alpha = 0.7) +
        geom_text(data = r$pts, aes(x = X, y = Y, label = paste0(Name, " (w=", Weight, ")")), vjust = -1.2, size = 3.2) +
        geom_segment(data = seg_df, aes(x = x1, y = y1, xend = x2, yend = y2, color = Model), linewidth = 1.4, alpha = 0.85) +
        geom_point(data = pts_opt, aes(x = X, y = Y, color = Model, shape = Model), size = 5, stroke = 1.3) +
        scale_size_continuous(range = c(3, 9), guide = "none") +
        scale_color_manual(values = c(
          "Minimax Segment" = "#e08283",
          "Rectilinear Minisum" = "#c0392b",
          "Gravity (Sq. Eucl.)" = "#f39c12",
          "Euclidean (Weiszfeld)" = "#2c3e50"
        )) +
        scale_shape_manual(values = c(
          "Rectilinear Minisum" = 8,
          "Gravity (Sq. Eucl.)" = 18,
          "Euclidean (Weiszfeld)" = 3
        ), guide = "none") +
        theme_minimal() +
        labs(x = "X", y = "Y", color = "Model Optimum", title = "Existing Facilities vs. Optimal Locations Across Models")
    })
  })
}