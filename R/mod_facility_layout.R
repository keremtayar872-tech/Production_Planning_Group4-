# R/mod_facility_layout.R
# General-purpose Facility Layout module
library(shiny)
library(ggplot2)
library(lpSolve)

# ==============================================================================
# SHARED HELPERS
# ==============================================================================
fl_split_line <- function(line) {
  trimws(unlist(strsplit(line, "[,;\t]+")))
}

fl_parse_labels <- function(txt) {
  vals <- trimws(unlist(strsplit(txt, "[,;\t\n]+")))
  vals[vals != ""]
}

fl_nonempty_lines <- function(txt) {
  lines <- trimws(unlist(strsplit(txt, "\n")))
  lines[lines != ""]
}

fl_parse_num_matrix <- function(txt, nrow_exp, ncol_exp, label = "Matrix") {
  lines <- fl_nonempty_lines(txt)
  validate(need(
    length(lines) == nrow_exp,
    sprintf("%s must have exactly %d rows (found %d).", label, nrow_exp, length(lines))
  ))
  mat <- matrix(0, nrow = nrow_exp, ncol = ncol_exp)
  for (i in seq_len(nrow_exp)) {
    parts <- fl_split_line(lines[i])
    validate(need(
      length(parts) == ncol_exp,
      sprintf("%s row %d must have %d values (found %d).", label, i, ncol_exp, length(parts))
    ))
    nums <- suppressWarnings(as.numeric(parts))
    validate(need(
      !any(is.na(nums)),
      sprintf("%s row %d contains a non-numeric value.", label, i)
    ))
    mat[i, ] <- nums
  }
  mat
}

fl_parse_cost_with_M <- function(txt, nrow_exp, ncol_exp) {
  lines <- fl_nonempty_lines(txt)
  validate(need(
    length(lines) == nrow_exp,
    sprintf("Matrix must have exactly %d rows (found %d).", nrow_exp, length(lines))
  ))
  mat <- matrix(0, nrow = nrow_exp, ncol = ncol_exp)
  m_mask <- matrix(FALSE, nrow = nrow_exp, ncol = ncol_exp)
  for (i in seq_len(nrow_exp)) {
    parts <- fl_split_line(lines[i])
    validate(need(
      length(parts) == ncol_exp,
      sprintf("Row %d must have %d entries (found %d).", i, ncol_exp, length(parts))
    ))
    for (j in seq_len(ncol_exp)) {
      tok <- toupper(parts[j])
      if (tok %in% c("M", "INF", "+INF", "-")) {
        m_mask[i, j] <- TRUE
        mat[i, j] <- 0
      } else {
        val <- suppressWarnings(as.numeric(parts[j]))
        validate(need(
          !is.na(val),
          sprintf("Invalid entry '%s' at row %d, column %d.", parts[j], i, j)
        ))
        mat[i, j] <- val
      }
    }
  }
  list(mat = mat, m_mask = m_mask)
}

fl_matrix_to_html <- function(mat_chr, row_names, col_names, highlight = NULL, extra_row = NULL, extra_col = NULL) {
  nr <- nrow(mat_chr)
  nc <- ncol(mat_chr)
  th_cells <- paste0("<th></th>", paste0("<th style='text-align:center;'>", col_names, "</th>", collapse = ""))
  if (!is.null(extra_col)) {
    th_cells <- paste0(th_cells, "<th style='text-align:center; background:#f4f6f7;'>", extra_col$title, "</th>")
  }
  body_rows <- character(nr)
  for (i in seq_len(nr)) {
    tds <- paste0("<td><strong>", row_names[i], "</strong></td>")
    for (j in seq_len(nc)) {
      bg <- ""
      fw <- ""
      if (!is.null(highlight)) {
        st <- highlight[i, j]
        if (st == "assign") {
          bg <- "background:#d1f2eb; color:#0e6251; border:2px solid #16a085;"
          fw <- "font-weight:bold;"
        } else if (st == "cross") {
          bg <- "background:#fdebd0; color:#935116;"
        } else if (st == "uncov") {
          bg <- "background:#ebf5fb; color:#1b4f72;"
        } else if (st == "M") {
          bg <- "background:#f2f3f4; color:#7f8c8d;"
        }
      }
      tds <- paste0(tds, sprintf("<td style='text-align:center; %s %s'>%s</td>", bg, fw, mat_chr[i, j]))
    }
    if (!is.null(extra_col)) {
      tds <- paste0(tds, sprintf("<td style='text-align:center; background:#f4f6f7;'><em>%s</em></td>", extra_col$vals[i]))
    }
    body_rows[i] <- paste0("<tr>", tds, "</tr>")
  }
  if (!is.null(extra_row)) {
    foot_tds <- paste0(
      "<td><em>", extra_row$title, "</em></td>",
      paste0("<td style='text-align:center; background:#f4f6f7;'><em>", extra_row$vals, "</em></td>", collapse = "")
    )
    if (!is.null(extra_col)) {
      foot_tds <- paste0(foot_tds, "<td style='background:#f4f6f7;'></td>")
    }
    body_rows <- c(body_rows, paste0("<tr>", foot_tds, "</tr>"))
  }
  tags$div(
    style = "overflow-x:auto;",
    HTML(paste0(
      "<table class='table table-bordered table-sm' style='width:auto; min-width:340px; font-size:0.9rem;'>",
      "<thead><tr>", th_cells, "</tr></thead><tbody>",
      paste(body_rows, collapse = ""),
      "</tbody></table>"
    ))
  )
}

# Hungarian Algorithm (Konig's theorem minimum line cover, supports M & dummy rows/cols)
fl_hungarian_solve <- function(work_mat, orig_mat, m_mask, row_names, col_names, sense = "min") {
  n <- nrow(work_mat)
  finite_vals <- work_mat[!m_mask]
  big_M <- max(1e9, if (length(finite_vals) > 0) max(abs(finite_vals)) * 1e6 + 1e6 else 1e9)
  mat <- work_mat
  mat[m_mask] <- big_M
  
  steps <- list()
  hl0 <- matrix("", nrow = n, ncol = n)
  hl0[m_mask] <- "M"
  
  disp_orig <- matrix(as.character(round(orig_mat, 2)), nrow = n, ncol = n)
  disp_orig[m_mask] <- "M"
  steps[[1]] <- list(
    title = "Step 0: Original Matrix",
    mat = disp_orig, hl = hl0,
    note = "M indicates a forbidden assignment. Zero-value dummy rows/columns are added if rectangular."
  )
  
  if (sense == "max") {
    disp_conv <- matrix(as.character(round(work_mat, 2)), nrow = n, ncol = n)
    disp_conv[m_mask] <- "M"
    steps[[length(steps) + 1]] <- list(
      title = "Conversion for Maximization (max(C) - C)",
      mat = disp_conv, hl = hl0,
      note = "Subtract each finite entry from the maximum finite value to convert maximization into minimization."
    )
  }
  
  # Step 1: Row reduction
  row_mins <- numeric(n)
  for (i in seq_len(n)) {
    avail <- mat[i, !m_mask[i, ]]
    validate(need(length(avail) > 0, sprintf("Row '%s' has no feasible assignment (all M).", row_names[i])))
    row_mins[i] <- min(avail)
    mat[i, !m_mask[i, ]] <- mat[i, !m_mask[i, ]] - row_mins[i]
  }
  disp1 <- matrix(as.character(round(mat, 2)), nrow = n, ncol = n)
  disp1[m_mask] <- "M"
  steps[[length(steps) + 1]] <- list(
    title = "Step 1: Subtract Row Minimums",
    mat = disp1, hl = hl0,
    extra_col = list(title = "Row Min", vals = as.character(round(row_mins, 2))),
    note = "Subtract the smallest finite value of each row from all finite entries in that row."
  )
  
  # Step 2: Column reduction
  col_mins <- numeric(n)
  for (j in seq_len(n)) {
    avail <- mat[!m_mask[, j], j]
    validate(need(length(avail) > 0, sprintf("Column '%s' has no feasible assignment (all M).", col_names[j])))
    col_mins[j] <- min(avail)
    mat[!m_mask[, j], j] <- mat[!m_mask[, j], j] - col_mins[j]
  }
  disp2 <- matrix(as.character(round(mat, 2)), nrow = n, ncol = n)
  disp2[m_mask] <- "M"
  steps[[length(steps) + 1]] <- list(
    title = "Step 2: Subtract Column Minimums",
    mat = disp2, hl = hl0,
    extra_row = list(title = "Col Min", vals = as.character(round(col_mins, 2))),
    note = "Subtract the smallest finite value of each column from all finite entries in that column."
  )
  
  find_max_matching <- function(zero_mat) {
    match_col <- integer(n)
    seen <- logical(n)
    dfs <- function(u) {
      for (v in seq_len(n)) {
        if (zero_mat[u, v] && !seen[v]) {
          seen[v] <<- TRUE
          if (match_col[v] == 0L || dfs(match_col[v])) {
            match_col[v] <<- u
            return(TRUE)
          }
        }
      }
      FALSE
    }
    row_order <- order(rowSums(zero_mat), seq_len(n))
    for (u in row_order) {
      seen <<- logical(n)
      dfs(u)
    }
    match_row <- integer(n)
    for (j in seq_len(n)) {
      if (match_col[j] != 0L) match_row[match_col[j]] <- j
    }
    list(match_row = match_row, match_col = match_col)
  }
  
  min_line_cover <- function(zero_mat, match_row, match_col) {
    marked_rows <- which(match_row == 0L)
    marked_cols <- integer(0)
    changed <- TRUE
    while (changed) {
      changed <- FALSE
      for (i in marked_rows) {
        zc <- which(zero_mat[i, ])
        new_c <- setdiff(zc, marked_cols)
        if (length(new_c) > 0) {
          marked_cols <- sort(c(marked_cols, new_c))
          changed <- TRUE
        }
      }
      for (j in marked_cols) {
        mr <- match_col[j]
        if (mr != 0L && !(mr %in% marked_rows)) {
          marked_rows <- sort(c(marked_rows, mr))
          changed <- TRUE
        }
      }
    }
    list(cov_rows = setdiff(seq_len(n), marked_rows), cov_cols = marked_cols)
  }
  
  final_mr <- NULL
  max_iter <- max(20L, n * n + 10L)
  tol <- max(1e-8, max(abs(work_mat[!m_mask]), 1) * 1e-10)
  
  for (it in seq_len(max_iter)) {
    zero_mat <- (!m_mask) & (abs(mat) <= tol)
    mm <- find_max_matching(zero_mat)
    n_assigned <- sum(mm$match_row > 0L)
    
    if (n_assigned == n) {
      final_mr <- mm$match_row
      disp_f <- matrix(as.character(round(mat, 2)), nrow = n, ncol = n)
      disp_f[m_mask] <- "M"
      hl_f <- matrix("", nrow = n, ncol = n)
      hl_f[m_mask] <- "M"
      for (i in seq_len(n)) hl_f[i, final_mr[i]] <- "assign"
      steps[[length(steps) + 1]] <- list(
        title = sprintf("Step 3 (Round %d): Optimal Zero Assignment (%d/%d)", it, n_assigned, n),
        mat = disp_f, hl = hl_f,
        note = "Green highlighted zeros represent the optimal assignment. Objective value is read from the ORIGINAL matrix."
      )
      break
    }
    
    cov <- min_line_cover(zero_mat, mm$match_row, mm$match_col)
    n_lines <- length(cov$cov_rows) + length(cov$cov_cols)
    uncov_vals <- numeric(0)
    hl_cov <- matrix("", nrow = n, ncol = n)
    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (m_mask[i, j]) {
          hl_cov[i, j] <- "M"
        } else {
          r_c <- i %in% cov$cov_rows
          c_c <- j %in% cov$cov_cols
          if (!r_c && !c_c) {
            hl_cov[i, j] <- "uncov"
            uncov_vals <- c(uncov_vals, mat[i, j])
          } else if (r_c && c_c) {
            hl_cov[i, j] <- "cross"
          }
        }
      }
    }
    validate(need(length(uncov_vals) > 0, "No feasible assignment exists under the specified M constraints."))
    theta <- min(uncov_vals)
    disp_c <- matrix(as.character(round(mat, 2)), nrow = n, ncol = n)
    disp_c[m_mask] <- "M"
    line_desc <- c(
      if (length(cov$cov_rows) > 0) paste0("Rows: ", paste(row_names[cov$cov_rows], collapse = ", ")),
      if (length(cov$cov_cols) > 0) paste0("Cols: ", paste(col_names[cov$cov_cols], collapse = ", "))
    )
    steps[[length(steps) + 1]] <- list(
      title = sprintf("Step 4 (Round %d): Minimum Covering Lines (%d < %d)", it, n_lines, n),
      mat = disp_c, hl = hl_cov,
      note = sprintf(
        "Lines — %s. Blue: uncovered (subtract %.2f) | Orange: intersection (add %.2f) | White: single line (unchanged).",
        paste(line_desc, collapse = " | "), theta, theta
      )
    )
    
    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (m_mask[i, j]) next
        r_c <- i %in% cov$cov_rows
        c_c <- j %in% cov$cov_cols
        if (!r_c && !c_c) {
          mat[i, j] <- mat[i, j] - theta
        } else if (r_c && c_c) {
          mat[i, j] <- mat[i, j] + theta
        }
      }
    }
    mat[abs(mat) <= tol] <- 0
  }
  
  validate(need(!is.null(final_mr), "Hungarian algorithm did not converge; check the input matrix."))
  
  lp_mat <- orig_mat
  if (sense == "min") {
    lp_mat[m_mask] <- big_M
    lp_sol <- lp.assign(lp_mat, direction = "min")
  } else {
    lp_mat[m_mask] <- -big_M
    lp_sol <- lp.assign(lp_mat, direction = "max")
  }
  opt_val <- sum(orig_mat[cbind(seq_len(n), final_mr)])
  list(assignment = final_mr, opt_val = opt_val, lp_val = lp_sol$objval, steps = steps)
}

# ==============================================================================
# SUB-MODULE 1: FROM-TO CHART, REL CHART, TCR, BLOCK SCORE, ROC, ALDEP & FMS
# ==============================================================================
layout_fromto_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    # ---- TAB 1: From-To Cost Matrix ----
    tabPanel(
      "From-To Cost Matrix",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("From-To Cost Inputs"),
          helpText("Formula: Cost_ij = Trips_ij x Distance_ij x Unit Cost. Comma-, semicolon-, or tab-separated values are accepted."),
          textInput(
            ns("ft_depts"), "Departments:",
            value = "", placeholder = "e.g., Dept1, Dept2, Dept3"
          ),
          numericInput(ns("ft_unit_cost"), "Handling Cost per Unit Distance:", value = 1, min = 0, step = 0.1),
          textAreaInput(
            ns("ft_dist"), "Distance Matrix (one row per line):",
            value = "", rows = 6,
            placeholder = "0, 10, 20\n10, 0, 15\n20, 15, 0"
          ),
          textAreaInput(
            ns("ft_trips"), "Trips Matrix (Row = From, Col = To):",
            value = "", rows = 6,
            placeholder = "0, 25, 10\n5, 0, 30\n0, 12, 0"
          )
        ),
        mainPanel(
          h4("Materials Handling Cost Matrix"),
          tags$p(style = "font-weight:bold; font-size:1.05rem; color:#16a085;", textOutput(ns("ft_summary_text"))),
          tableOutput(ns("ft_cost_table")),
          hr(),
          fluidRow(
            column(6, h5("Top Cost Flow Pairs"), tableOutput(ns("ft_top_table"))),
            column(6, h5("Cost Flow Heatmap"), plotOutput(ns("ft_heatmap"), height = "300px"))
          )
        )
      )
    ),
    
    # ---- TAB 2: From-To from Routings ----
    tabPanel(
      "From Routings",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Product Routing Inputs"),
          helpText("One routing per line: Name, Qty, Size_Multiplier, Route (hyphen-separated). Cells below the diagonal indicate backtracking."),
          textInput(
            ns("rt_depts"), "Departments in Flow Order:",
            value = "", placeholder = "e.g., A, B, C, D, E"
          ),
          textAreaInput(
            ns("rt_data"), "Component Routings:",
            value = "", rows = 6,
            placeholder = "Part1, 20, 1, A-B-C-D\nPart2, 10, 2, A-C-B-D"
          )
        ),
        mainPanel(
          h4("Equivalent Moves From-To Matrix"),
          tags$p(style = "font-weight:bold; color:#c0392b;", textOutput(ns("rt_bt_text"))),
          tableOutput(ns("rt_table")),
          fluidRow(
            column(5, h5("Backtracking Flows"), tableOutput(ns("rt_bt_table"))),
            column(7, h5("Flow Heatmap (Red Outline = Backtracking)"), plotOutput(ns("rt_heatmap"), height = "300px"))
          )
        )
      )
    ),
    
    # ---- TAB 3: Rel Chart, TCR, Placement Sequence & Block Score ----
    tabPanel(
      "Rel Chart, TCR & Score",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Relationship Chart Inputs"),
          helpText("Standard codes: A, E, I, O, U, X. Unentered pairs default to U."),
          textInput(
            ns("rel_depts"), "Departments:",
            value = "", placeholder = "e.g., Dept1, Dept2, Dept3, Dept4"
          ),
          textAreaInput(
            ns("rel_text"), "Pairwise Ratings (i, j, Code — 1-based indices):",
            value = "", rows = 7,
            placeholder = "1, 2, A\n1, 3, E\n2, 3, I\n2, 4, X"
          ),
          hr(),
          h5("Evaluate a Layout (Optional)"),
          textAreaInput(
            ns("rel_custom_adj"), "Option A — Adjacent Pairs (e.g., 1-2, 2-3):",
            value = "", rows = 2,
            placeholder = "1-2, 2-3, 1-4"
          ),
          textAreaInput(
            ns("rel_rects"), "Option B — Block Coordinates (DeptIndex, xmin, xmax, ymin, ymax):",
            value = "", rows = 4,
            placeholder = "1, 0, 10, 0, 5\n2, 10, 20, 0, 5"
          ),
          helpText("TCR weights: A=6, E=5, I=4, O=3, U=2, X=1. Adjacency score weights: A=64, E=16, I=4, O=1, U=0, X=-1024.")
        ),
        mainPanel(
          h4("Activity Relationship Matrix (AEIOUX)"),
          tableOutput(ns("rel_matrix_table")),
          h5("Relationship Worksheet"),
          tableOutput(ns("rel_worksheet_table")),
          fluidRow(
            column(6,
                   h4("CORELAP Total Closeness Rating (TCR)"),
                   tableOutput(ns("rel_tcr_table"))
            ),
            column(6,
                   h4("Relationship Diagram Placement Order"),
                   tableOutput(ns("rel_seq_table"))
            )
          ),
          hr(),
          fluidRow(
            column(6,
                   h4("Option A: Adjacent Pair Score"),
                   tags$p(style = "font-weight:bold; color:#16a085;", textOutput(ns("rel_custom_score_text"))),
                   tableOutput(ns("rel_custom_score_table"))
            ),
            column(6,
                   h4("Option B: Block Layout Geometry Score"),
                   tags$p(style = "font-weight:bold; color:#16a085;", textOutput(ns("rel_block_score_text"))),
                   tableOutput(ns("rel_block_adj_table"))
            )
          ),
          plotOutput(ns("rel_block_plot"), height = "270px")
        )
      )
    ),
    
    # ---- TAB 4: Rank Order Clustering (GT) ----
    tabPanel(
      "Rank Order Clustering (GT)",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Part-Machine Matrix Inputs"),
          helpText("First row = machine headers; first column = part names. Entries: 1/0 or X/blank. Comma-, semicolon-, or tab-separated."),
          textAreaInput(
            ns("roc_data"), "Part-Machine Matrix:",
            value = "", rows = 9,
            placeholder = "Part, M1, M2, M3, M4\nP1, 1, 0, 1, 0\nP2, 0, 1, 0, 1"
          )
        ),
        mainPanel(
          h4("Rank Order Clustering (ROC) Output"),
          tags$p(style = "font-weight:bold; color:#16a085;", textOutput(ns("roc_status_text"))),
          plotOutput(ns("roc_final_plot"), height = "320px"),
          hr(),
          h5("Iteration 1 — Row Binary Weights (Before Row Sort)"),
          tableOutput(ns("roc_row_step_table")),
          h5("Iteration 1 — Column Binary Weights (After Row Sort, Before Col Sort)"),
          tableOutput(ns("roc_col_step_table")),
          h5("Final Clustered Matrix"),
          tableOutput(ns("roc_final_table"))
        )
      )
    ),
    
    # ---- TAB 5: ALDEP Sweep & FMS Output Rate ----
    tabPanel(
      "ALDEP Sweep & FMS",
      br(),
      fluidRow(
        column(
          6,
          wellPanel(
            h4("ALDEP Vertical Sweep Placement"),
            fluidRow(
              column(4, numericInput(ns("aldep_w"), "Grid Width:", value = 6, min = 2, max = 30)),
              column(4, numericInput(ns("aldep_h"), "Grid Height:", value = 6, min = 2, max = 30)),
              column(4, numericInput(ns("aldep_sweep"), "Sweep Width:", value = 2, min = 1, max = 10))
            ),
            textAreaInput(
              ns("aldep_depts"), "Departments in Placement Order (Name, Area Squares):",
              value = "", rows = 5,
              placeholder = "A, 12\nB, 8\nC, 6"
            )
          ),
          plotOutput(ns("aldep_plot"), height = "340px")
        ),
        column(
          6,
          wellPanel(
            h4("FMS Bottleneck Output Rate"),
            helpText("Formula: Output Rate = min(mu_i / e_i), where mu_i = processing rate and e_i = expected visits per job."),
            textAreaInput(
              ns("fms_data"), "Machines (Name, Rate mu_i, Expected Visits e_i):",
              value = "", rows = 5,
              placeholder = "M1, 10, 2\nM2, 8, 2.5\nM3, 12, 1"
            )
          ),
          tags$p(style = "font-weight:bold; font-size:1.05rem; color:#c0392b;", textOutput(ns("fms_text"))),
          tableOutput(ns("fms_table")),
          plotOutput(ns("fms_plot"), height = "250px")
        )
      )
    )
  )
}

layout_fromto_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # ---- TAB 1: From-To Cost ----
    ft_res <- reactive({
      validate(need(nzchar(trimws(input$ft_depts)), "Enter department names, distance matrix, and trips matrix to calculate."))
      depts <- fl_parse_labels(input$ft_depts)
      n <- length(depts)
      validate(need(n >= 2, "Enter at least 2 departments."))
      validate(need(nzchar(trimws(input$ft_dist)), "Enter the distance matrix."))
      validate(need(nzchar(trimws(input$ft_trips)), "Enter the trips matrix."))
      
      dmat <- fl_parse_num_matrix(input$ft_dist, n, n, "Distance matrix")
      tmat <- fl_parse_num_matrix(input$ft_trips, n, n, "Trips matrix")
      uc <- input$ft_unit_cost
      validate(need(!is.na(uc) && uc >= 0, "Unit handling cost must be non-negative."))
      
      cmat <- tmat * dmat * uc
      rtot <- rowSums(cmat)
      ctot <- colSums(cmat)
      gtot <- sum(cmat)
      
      df <- as.data.frame(round(cmat, 2))
      colnames(df) <- depts
      df <- cbind(From = depts, df, Total = round(rtot, 2))
      tot_row <- data.frame(From = "Total", stringsAsFactors = FALSE)
      for (j in seq_len(n)) tot_row[[depts[j]]] <- round(ctot[j], 2)
      tot_row$Total <- round(gtot, 2)
      df <- rbind(df, tot_row)
      
      pairs <- expand.grid(i = seq_len(n), j = seq_len(n))
      pairs <- pairs[pairs$i != pairs$j, , drop = FALSE]
      pair_df <- data.frame(
        Pair = paste0(depts[pairs$i], " -> ", depts[pairs$j]),
        Trips = tmat[cbind(pairs$i, pairs$j)],
        Distance = dmat[cbind(pairs$i, pairs$j)],
        Cost = round(cmat[cbind(pairs$i, pairs$j)], 2),
        stringsAsFactors = FALSE
      )
      pair_df <- pair_df[pair_df$Cost > 0, , drop = FALSE]
      pair_df <- pair_df[order(-pair_df$Cost), , drop = FALSE]
      top_df <- if (nrow(pair_df) > 0) head(pair_df, 8) else data.frame(Pair = "No positive cost flows", Trips = 0, Distance = 0, Cost = 0)
      
      heat_df <- data.frame(
        From = factor(depts[rep(seq_len(n), times = n)], levels = rev(depts)),
        To = factor(depts[rep(seq_len(n), each = n)], levels = depts),
        Cost = as.vector(cmat)
      )
      list(df = df, gtot = gtot, top_df = top_df, heat_df = heat_df)
    })
    
    output$ft_summary_text <- renderText({
      sprintf("Total Materials Handling Cost = %s", format(round(ft_res()$gtot, 2), big.mark = ",", nsmall = 2))
    })
    output$ft_cost_table <- renderTable({ ft_res()$df }, digits = 2, rownames = FALSE)
    output$ft_top_table <- renderTable({ ft_res()$top_df }, digits = 2, rownames = FALSE)
    output$ft_heatmap <- renderPlot({
      ggplot(ft_res()$heat_df, aes(x = To, y = From, fill = Cost)) +
        geom_tile(color = "white") +
        geom_text(aes(label = ifelse(Cost > 0, sprintf("%.1f", Cost), "")), size = 3.2) +
        scale_fill_gradient(low = "#ebf5fb", high = "#1abc9c") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
        labs(x = "To", y = "From", fill = "Cost")
    })
    
    # ---- TAB 2: From-To from Routings ----
    rt_res <- reactive({
      validate(need(nzchar(trimws(input$rt_depts)) && nzchar(trimws(input$rt_data)),
                    "Enter departments in flow order and at least one routing."))
      depts <- fl_parse_labels(input$rt_depts)
      n <- length(depts)
      validate(need(n >= 2, "Enter at least 2 departments."))
      lines <- fl_nonempty_lines(input$rt_data)
      validate(need(length(lines) >= 1, "Enter at least 1 routing line."))
      
      ft <- matrix(0, nrow = n, ncol = n, dimnames = list(depts, depts))
      for (k in seq_along(lines)) {
        parts <- fl_split_line(lines[k])
        validate(need(length(parts) == 4, sprintf("Line %d must be: Name, Qty, Multiplier, Route", k)))
        qty <- suppressWarnings(as.numeric(parts[2]))
        mult <- suppressWarnings(as.numeric(parts[3]))
        validate(need(!is.na(qty) && !is.na(mult), sprintf("Non-numeric Qty/Multiplier on line %d.", k)))
        eq <- qty * mult
        seq_d <- trimws(unlist(strsplit(parts[4], "-")))
        validate(need(all(seq_d %in% depts), sprintf("Line %d contains a department not listed in flow order.", k)))
        if (length(seq_d) >= 2) {
          for (s in seq_len(length(seq_d) - 1)) {
            ft[seq_d[s], seq_d[s + 1]] <- ft[seq_d[s], seq_d[s + 1]] + eq
          }
        }
      }
      
      bt_list <- list()
      idx <- 1
      for (i in seq_len(n)) {
        for (j in seq_len(n)) {
          if (j < i && ft[i, j] > 0) {
            bt_list[[idx]] <- data.frame(
              Backtrack_Pair = paste0(depts[i], " -> ", depts[j]),
              Equivalent_Moves = ft[i, j],
              stringsAsFactors = FALSE
            )
            idx <- idx + 1
          }
        }
      }
      bt_df <- if (length(bt_list) > 0) do.call(rbind, bt_list) else {
        data.frame(Backtrack_Pair = "None", Equivalent_Moves = 0, stringsAsFactors = FALSE)
      }
      bt_total <- sum(ft[row(ft) > col(ft)])
      
      tbl <- cbind(From = depts, as.data.frame(ft))
      heat_df <- expand.grid(i = seq_len(n), j = seq_len(n))
      heat_df$From <- factor(depts[heat_df$i], levels = rev(depts))
      heat_df$To <- factor(depts[heat_df$j], levels = depts)
      heat_df$Moves <- ft[cbind(heat_df$i, heat_df$j)]
      heat_df$BT <- (heat_df$j < heat_df$i) & (heat_df$Moves > 0)
      
      list(tbl = tbl, bt_df = bt_df, bt_total = bt_total, heat_df = heat_df)
    })
    
    output$rt_bt_text <- renderText({
      sprintf("Total Backtracking Moves (below diagonal) = %.2f equivalent moves", rt_res()$bt_total)
    })
    output$rt_table <- renderTable({ rt_res()$tbl }, digits = 2, rownames = FALSE)
    output$rt_bt_table <- renderTable({ rt_res()$bt_df }, digits = 2, rownames = FALSE)
    output$rt_heatmap <- renderPlot({
      df <- rt_res()$heat_df
      ggplot(df, aes(x = To, y = From, fill = Moves)) +
        geom_tile(color = "white", linewidth = 0.6) +
        geom_tile(data = df[df$BT, , drop = FALSE], fill = "#fadbd8", color = "#c0392b", linewidth = 1.1) +
        geom_text(aes(label = ifelse(Moves > 0, round(Moves, 2), "")), fontface = "bold", size = 3.8) +
        scale_fill_gradient(low = "#f4f6f7", high = "#3498db") +
        theme_minimal() +
        labs(x = "To", y = "From", fill = "Moves")
    })
    
    # ---- TAB 3: Rel Chart, Worksheet, TCR, Sequence & Block Score ----
    rel_parsed <- reactive({
      validate(need(nzchar(trimws(input$rel_depts)), "Enter department names and pairwise AEIOUX ratings."))
      depts <- fl_parse_labels(input$rel_depts)
      n <- length(depts)
      validate(need(n >= 2, "Enter at least 2 departments."))
      
      mat <- matrix("U", nrow = n, ncol = n)
      diag(mat) <- "—"
      valid_codes <- c("A", "E", "I", "O", "U", "X")
      
      lines <- fl_nonempty_lines(input$rel_text)
      validate(need(length(lines) >= 1, "Enter at least one pairwise rating (i, j, Code)."))
      for (k in seq_along(lines)) {
        parts <- fl_split_line(lines[k])
        validate(need(length(parts) == 3, sprintf("Rating line %d must be: i, j, Code", k)))
        i <- suppressWarnings(as.integer(parts[1]))
        j <- suppressWarnings(as.integer(parts[2]))
        code <- toupper(parts[3])
        validate(need(
          !is.na(i) && !is.na(j) && i >= 1 && i <= n && j >= 1 && j <= n && i != j,
          sprintf("Invalid department indices on line %d.", k)
        ))
        validate(need(code %in% valid_codes, sprintf("Code '%s' on line %d must be one of A, E, I, O, U, X.", code, k)))
        mat[i, j] <- code
        mat[j, i] <- code
      }
      
      tcr_map <- c(A = 6, E = 5, I = 4, O = 3, U = 2, X = 1)
      adj_map <- c(A = 64, E = 16, I = 4, O = 1, U = 0, X = -1024)
      
      # TCR table
      tcr_vals <- numeric(n)
      rat_strs <- character(n)
      for (i in seq_len(n)) {
        others <- mat[i, -i]
        tcr_vals[i] <- sum(unname(tcr_map[others]))
        rat_strs[i] <- paste(others, collapse = ", ")
      }
      tcr_df <- data.frame(ID = seq_len(n), Department = depts, Ratings = rat_strs, TCR = tcr_vals, stringsAsFactors = FALSE)
      tcr_df <- tcr_df[order(-tcr_df$TCR, tcr_df$ID), , drop = FALSE]
      
      # Relationship Worksheet (rows = A, E, I, O, U, X; cols = dept IDs)
      ws_mat <- matrix("", nrow = length(valid_codes), ncol = n)
      for (r_idx in seq_along(valid_codes)) {
        cd <- valid_codes[r_idx]
        for (j in seq_len(n)) {
          nbrs <- which(mat[, j] == cd)
          ws_mat[r_idx, j] <- if (length(nbrs) > 0) paste(nbrs, collapse = "-") else ""
        }
      }
      ws_df <- cbind(Rel = valid_codes, as.data.frame(ws_mat, stringsAsFactors = FALSE))
      colnames(ws_df) <- c("Rel", paste0("D", seq_len(n)))
      
      # Relationship Diagram Placement Sequence
      init_score <- function(idx) {
        vals <- mat[idx, -idx]
        c(sum(vals == "A"), sum(vals == "E"), sum(vals == "I"), sum(vals == "O"), -sum(vals == "X"), -idx)
      }
      ord_first <- order(
        sapply(seq_len(n), function(i) -init_score(i)[1]),
        sapply(seq_len(n), function(i) -init_score(i)[2]),
        sapply(seq_len(n), function(i) -init_score(i)[3]),
        sapply(seq_len(n), function(i) -init_score(i)[4]),
        sapply(seq_len(n), function(i) -init_score(i)[5]),
        seq_len(n)
      )
      placed <- ord_first[1]
      unplaced <- setdiff(seq_len(n), placed)
      seq_rows <- list(data.frame(
        Step = 1, Chosen = paste0(placed, " (", depts[placed], ")"),
        Combined_Rating = sprintf("Start (%d A, %d E)", sum(mat[placed, -placed] == "A"), sum(mat[placed, -placed] == "E")),
        stringsAsFactors = FALSE
      ))
      step_no <- 2
      while (length(unplaced) > 0) {
        scores <- lapply(unplaced, function(u) {
          vals <- mat[u, placed]
          all_v <- mat[u, -u]
          c(sum(vals == "A"), sum(vals == "E"), sum(vals == "I"), sum(vals %in% c("O", "U")), -sum(vals == "X"),
            sum(vals == "O"), sum(all_v == "A"), sum(all_v == "E"), sum(all_v == "I"))
        })
        score_mat <- do.call(rbind, scores)
        pick_ord <- order(
          -score_mat[, 1], -score_mat[, 2], -score_mat[, 3], -score_mat[, 4], -score_mat[, 5],
          -score_mat[, 6], -score_mat[, 7], -score_mat[, 8], -score_mat[, 9], unplaced
        )
        nxt <- unplaced[pick_ord[1]]
        comb_vals <- mat[nxt, placed]
        comb_str <- paste0(
          strrep("A", sum(comb_vals == "A")),
          strrep("E", sum(comb_vals == "E")),
          strrep("I", sum(comb_vals == "I")),
          strrep("*", sum(comb_vals %in% c("O", "U"))),
          strrep("X", sum(comb_vals == "X"))
        )
        seq_rows[[step_no]] <- data.frame(
          Step = step_no,
          Chosen = paste0(nxt, " (", depts[nxt], ")"),
          Combined_Rating = comb_str,
          stringsAsFactors = FALSE
        )
        placed <- c(placed, nxt)
        unplaced <- setdiff(unplaced, nxt)
        step_no <- step_no + 1
      }
      seq_df <- do.call(rbind, seq_rows)
      
      # Option A: Custom adjacent pairs
      c_txt <- trimws(input$rel_custom_adj)
      c_score_df <- NULL
      c_total <- NULL
      if (nzchar(c_txt)) {
        toks <- fl_parse_labels(c_txt)
        rows <- lapply(toks, function(tk) {
          ab <- suppressWarnings(as.integer(trimws(unlist(strsplit(tk, "-")))))
          if (length(ab) == 2 && !any(is.na(ab)) && all(ab >= 1 & ab <= n) && ab[1] != ab[2]) {
            cd <- mat[ab[1], ab[2]]
            data.frame(Pair = paste0(ab[1], "-", ab[2]), Rating = cd, Points = unname(adj_map[cd]), stringsAsFactors = FALSE)
          } else {
            NULL
          }
        })
        rows <- Filter(Negate(is.null), rows)
        if (length(rows) > 0) {
          c_score_df <- do.call(rbind, rows)
          c_total <- sum(c_score_df$Points)
        }
      }
      
      # Option B: Block layout coordinates
      b_rects <- NULL
      b_adj_df <- NULL
      b_total <- NULL
      r_txt <- trimws(input$rel_rects)
      if (nzchar(r_txt)) {
        rlines <- fl_nonempty_lines(r_txt)
        r_rows <- lapply(seq_along(rlines), function(k) {
          ps <- fl_split_line(rlines[k])
          validate(need(length(ps) == 5, sprintf("Block coordinate line %d must be: DeptIndex, xmin, xmax, ymin, ymax", k)))
          id_v <- suppressWarnings(as.integer(ps[1]))
          coords <- suppressWarnings(as.numeric(ps[2:5]))
          validate(need(!is.na(id_v) && id_v >= 1 && id_v <= n && !any(is.na(coords)),
                        sprintf("Invalid values on block coordinate line %d.", k)))
          validate(need(coords[2] > coords[1] && coords[4] > coords[3],
                        sprintf("Line %d requires xmax > xmin and ymax > ymin.", k)))
          data.frame(id = id_v, label = paste0(id_v, " ", depts[id_v]),
                     xmin = coords[1], xmax = coords[2], ymin = coords[3], ymax = coords[4],
                     stringsAsFactors = FALSE)
        })
        b_rects <- do.call(rbind, r_rows)
        adj_pairs <- list()
        seen_keys <- character(0)
        kk <- 1
        if (nrow(b_rects) >= 2) {
          for (a in 1:(nrow(b_rects) - 1)) {
            for (b in (a + 1):nrow(b_rects)) {
              ra <- b_rects[a, ]; rb <- b_rects[b, ]
              if (ra$id == rb$id) next
              key <- paste(min(ra$id, rb$id), max(ra$id, rb$id), sep = "-")
              if (key %in% seen_keys) next
              v_touch <- (abs(ra$xmax - rb$xmin) < 1e-8 || abs(rb$xmax - ra$xmin) < 1e-8) &&
                (min(ra$ymax, rb$ymax) > max(ra$ymin, rb$ymin) + 1e-8)
              h_touch <- (abs(ra$ymax - rb$ymin) < 1e-8 || abs(rb$ymax - ra$ymin) < 1e-8) &&
                (min(ra$xmax, rb$xmax) > max(ra$xmin, rb$xmin) + 1e-8)
              if (v_touch || h_touch) {
                seen_keys <- c(seen_keys, key)
                cd <- mat[ra$id, rb$id]
                adj_pairs[[kk]] <- data.frame(Pair = key, Rating = cd, Points = unname(adj_map[cd]), stringsAsFactors = FALSE)
                kk <- kk + 1
              }
            }
          }
        }
        b_adj_df <- if (length(adj_pairs) > 0) {
          tmp <- do.call(rbind, adj_pairs)
          tmp[order(-tmp$Points, tmp$Pair), , drop = FALSE]
        } else {
          data.frame(Pair = "No shared borders detected", Rating = "", Points = 0, stringsAsFactors = FALSE)
        }
        b_total <- sum(b_adj_df$Points)
      }
      
      disp_mat <- as.data.frame(mat, stringsAsFactors = FALSE)
      colnames(disp_mat) <- paste0("D", seq_len(n))
      disp_mat <- cbind(Dept = paste0(seq_len(n), ": ", depts), disp_mat)
      
      list(
        disp_mat = disp_mat, ws_df = ws_df, tcr_df = tcr_df, seq_df = seq_df,
        c_score_df = c_score_df, c_total = c_total,
        b_rects = b_rects, b_adj_df = b_adj_df, b_total = b_total
      )
    })
    
    output$rel_matrix_table <- renderTable({ rel_parsed()$disp_mat }, rownames = FALSE)
    output$rel_worksheet_table <- renderTable({ rel_parsed()$ws_df }, rownames = FALSE)
    output$rel_tcr_table <- renderTable({ rel_parsed()$tcr_df }, digits = 0, rownames = FALSE)
    output$rel_seq_table <- renderTable({ rel_parsed()$seq_df }, digits = 0, rownames = FALSE)
    
    output$rel_custom_score_text <- renderText({
      r <- rel_parsed()
      if (is.null(r$c_total)) "Optional: enter adjacent pairs (Option A)." else sprintf("Total Adjacency Score = %d", r$c_total)
    })
    output$rel_custom_score_table <- renderTable({
      r <- rel_parsed()
      if (is.null(r$c_score_df)) NULL else r$c_score_df
    }, digits = 0, rownames = FALSE)
    
    output$rel_block_score_text <- renderText({
      r <- rel_parsed()
      if (is.null(r$b_total)) "Optional: enter block coordinates (Option B)." else sprintf("Geometric Adjacency Score = %d", r$b_total)
    })
    output$rel_block_adj_table <- renderTable({
      r <- rel_parsed()
      if (is.null(r$b_adj_df)) NULL else r$b_adj_df
    }, digits = 0, rownames = FALSE)
    
    output$rel_block_plot <- renderPlot({
      r <- rel_parsed()
      validate(need(!is.null(r$b_rects), "Enter block coordinates in Option B to visualize the block layout."))
      ggplot(r$b_rects) +
        geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = label),
                  color = "#2c3e50", linewidth = 0.9, alpha = 0.75, show.legend = FALSE) +
        geom_text(aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = label),
                  fontface = "bold", size = 3.6) +
        coord_equal() +
        theme_minimal() +
        labs(title = sprintf("Block Layout (Score = %d)", r$b_total), x = "X", y = "Y")
    })
    
    # ---- TAB 4: Rank Order Clustering (GT) ----
    roc_res <- reactive({
      validate(need(nzchar(trimws(input$roc_data)), "Enter a binary part-machine matrix (header row + part rows)."))
      lines <- fl_nonempty_lines(input$roc_data)
      validate(need(length(lines) >= 3, "Provide a header row and at least 2 part rows."))
      hdr <- fl_split_line(lines[1])
      col_names <- hdr[-1]
      nc <- length(col_names)
      validate(need(nc >= 2, "Provide at least 2 machine columns."))
      nr <- length(lines) - 1
      row_names <- character(nr)
      mat <- matrix(0L, nrow = nr, ncol = nc)
      for (i in seq_len(nr)) {
        parts <- fl_split_line(lines[i + 1])
        validate(need(length(parts) == nc + 1, sprintf("Part row %d must have %d entries.", i, nc + 1)))
        row_names[i] <- parts[1]
        toks <- toupper(parts[-1])
        mat[i, ] <- ifelse(toks %in% c("1", "X", "YES"), 1L, 0L)
      }
      
      cur_mat <- mat
      cur_r <- row_names
      cur_c <- col_names
      step1_row_df <- NULL
      step1_col_df <- NULL
      iters_done <- 0
      
      for (it in seq_len(25)) {
        rw_wts <- 2^seq(nc - 1, 0, by = -1)
        row_vals <- as.numeric(cur_mat %*% rw_wts)
        if (it == 1) {
          step1_row_df <- cbind(Part = cur_r, as.data.frame(ifelse(cur_mat == 1L, "X", ""), stringsAsFactors = FALSE), Row_Value = row_vals)
          colnames(step1_row_df) <- c("Part", cur_c, "Row_Value")
        }
        r_ord <- order(-row_vals, seq_len(nr))
        cur_mat <- cur_mat[r_ord, , drop = FALSE]
        cur_r <- cur_r[r_ord]
        
        cw_wts <- 2^seq(nr - 1, 0, by = -1)
        col_vals <- as.numeric(cw_wts %*% cur_mat)
        if (it == 1) {
          tmp_c <- cbind(Part = cur_r, as.data.frame(ifelse(cur_mat == 1L, "X", ""), stringsAsFactors = FALSE), Row_Wt = as.character(cw_wts))
          colnames(tmp_c) <- c("Part", cur_c, "Row_Wt")
          val_row <- data.frame(Part = "Col Value", stringsAsFactors = FALSE)
          for (j in seq_len(nc)) val_row[[cur_c[j]]] <- as.character(col_vals[j])
          val_row$Row_Wt <- ""
          step1_col_df <- rbind(tmp_c, val_row)
        }
        c_ord <- order(-col_vals, seq_len(nc))
        cur_mat <- cur_mat[, c_ord, drop = FALSE]
        cur_c <- cur_c[c_ord]
        
        iters_done <- it
        if (identical(r_ord, seq_len(nr)) && identical(c_ord, seq_len(nc))) break
      }
      
      final_df <- cbind(Part = cur_r, as.data.frame(ifelse(cur_mat == 1L, "X", ""), stringsAsFactors = FALSE))
      colnames(final_df) <- c("Part", cur_c)
      
      plot_df <- expand.grid(r = seq_len(nr), c = seq_len(nc))
      plot_df$Part <- factor(cur_r[plot_df$r], levels = rev(cur_r))
      plot_df$Machine <- factor(cur_c[plot_df$c], levels = cur_c)
      plot_df$Val <- cur_mat[cbind(plot_df$r, plot_df$c)]
      
      list(step1_row_df = step1_row_df, step1_col_df = step1_col_df,
           final_df = final_df, plot_df = plot_df, iters_done = iters_done,
           row_ord = cur_r, col_ord = cur_c)
    })
    
    output$roc_status_text <- renderText({
      r <- roc_res()
      sprintf("Converged in %d iteration(s). Row order: %s | Machine order: %s",
              r$iters_done, paste(r$row_ord, collapse = "-"), paste(r$col_ord, collapse = "-"))
    })
    output$roc_row_step_table <- renderTable({ roc_res()$step1_row_df }, digits = 0, rownames = FALSE)
    output$roc_col_step_table <- renderTable({ roc_res()$step1_col_df }, rownames = FALSE)
    output$roc_final_table <- renderTable({ roc_res()$final_df }, rownames = FALSE)
    output$roc_final_plot <- renderPlot({
      ggplot(roc_res()$plot_df, aes(x = Machine, y = Part, fill = factor(Val))) +
        geom_tile(color = "white", linewidth = 0.8) +
        geom_text(aes(label = ifelse(Val == 1L, "X", "")), color = "white", fontface = "bold", size = 4) +
        scale_fill_manual(values = c("0" = "#f2f3f4", "1" = "#16a085"), guide = "none") +
        theme_minimal() +
        labs(title = "Final ROC Matrix", x = "Machines (Sorted)", y = "Parts (Sorted)")
    })
    
    # ---- TAB 5: ALDEP Sweep & FMS Output Rate ----
    output$aldep_plot <- renderPlot({
      validate(need(nzchar(trimws(input$aldep_depts)), "Enter department names and area squares to plot the ALDEP sweep."))
      W <- input$aldep_w
      H <- input$aldep_h
      SW <- max(1, min(input$aldep_sweep, W))
      lines <- fl_nonempty_lines(input$aldep_depts)
      validate(need(length(lines) >= 1, "Enter at least 1 department."))
      
      path_x <- integer(0); path_y <- integer(0)
      strip_idx <- 1
      c_start <- 1
      while (c_start <= W) {
        c_end <- min(c_start + SW - 1, W)
        cols <- c_start:c_end
        rows <- if (strip_idx %% 2 == 1) seq(H, 1, by = -1) else seq(1, H, by = 1)
        for (ry in rows) {
          for (cx in cols) {
            path_x <- c(path_x, cx)
            path_y <- c(path_y, ry)
          }
        }
        c_start <- c_end + 1
        strip_idx <- strip_idx + 1
      }
      
      grid_df <- data.frame(x = path_x, y = path_y, Dept = "Empty", Label = "", stringsAsFactors = FALSE)
      dept_names <- character(0)
      total_sq <- 0
      ptr <- 1
      for (ln in lines) {
        ps <- fl_split_line(ln)
        validate(need(length(ps) == 2, "Each ALDEP line must be: Name, Area_Squares"))
        nm <- ps[1]
        sq <- suppressWarnings(as.integer(ps[2]))
        validate(need(!is.na(sq) && sq >= 0, "Area squares must be a non-negative integer."))
        total_sq <- total_sq + sq
        if (!(nm %in% dept_names) && sq > 0) dept_names <- c(dept_names, nm)
        for (k in seq_len(sq)) {
          if (ptr <= nrow(grid_df)) {
            grid_df$Dept[ptr] <- nm
            grid_df$Label[ptr] <- paste0(nm, "\n", k)
            ptr <- ptr + 1
          }
        }
      }
      validate(need(total_sq <= W * H,
                    sprintf("Total area squares (%d) exceeds grid capacity (%d x %d = %d).", total_sq, W, H, W * H)))
      
      pal <- c("Empty" = "#f8f9fa")
      if (length(dept_names) > 0) {
        d_cols <- grDevices::hcl.colors(length(dept_names), palette = "Set 3")
        names(d_cols) <- dept_names
        pal <- c(pal, d_cols)
      }
      
      ggplot(grid_df, aes(x = x, y = y, fill = Dept)) +
        geom_tile(color = "#2c3e50", linewidth = 0.6) +
        geom_text(aes(label = Label), size = 3.1, fontface = "bold") +
        scale_fill_manual(values = pal) +
        scale_x_continuous(breaks = 1:W) +
        scale_y_continuous(breaks = 1:H) +
        coord_equal() +
        theme_minimal() +
        theme(panel.grid = element_blank()) +
        labs(title = sprintf("ALDEP Vertical Sweep (%dx%d, Sweep Width = %d)", W, H, SW),
             x = "Column", y = "Row", fill = "Dept")
    })
    
    fms_res <- reactive({
      validate(need(nzchar(trimws(input$fms_data)), "Enter machine rates and expected visits to compute FMS output rate."))
      lines <- fl_nonempty_lines(input$fms_data)
      validate(need(length(lines) >= 1, "Enter at least 1 machine."))
      rows <- lapply(seq_along(lines), function(k) {
        ps <- fl_split_line(lines[k])
        validate(need(length(ps) == 3, sprintf("FMS line %d must be: Name, Rate_mu, Visits_e", k)))
        mu <- suppressWarnings(as.numeric(ps[2]))
        ei <- suppressWarnings(as.numeric(ps[3]))
        validate(need(!is.na(mu) && !is.na(ei) && mu > 0 && ei > 0, "mu_i and e_i must be positive numbers."))
        data.frame(Machine = ps[1], Processing_Rate_mu = mu, Expected_Visits_e = ei,
                   Effective_Rate = round(mu / ei, 4), stringsAsFactors = FALSE)
      })
      df <- do.call(rbind, rows)
      bn <- min(df$Effective_Rate)
      df$Status <- ifelse(abs(df$Effective_Rate - bn) < 1e-9, "BOTTLENECK", "")
      list(df = df, output_rate = bn, bn_names = df$Machine[df$Status == "BOTTLENECK"])
    })
    
    output$fms_text <- renderText({
      r <- fms_res()
      sprintf("System Output Rate = %.4f jobs/period (Bottleneck: %s)", r$output_rate, paste(r$bn_names, collapse = ", "))
    })
    output$fms_table <- renderTable({ fms_res()$df }, digits = 4, rownames = FALSE)
    output$fms_plot <- renderPlot({
      df <- fms_res()$df
      ggplot(df, aes(x = Machine, y = Effective_Rate, fill = Status == "BOTTLENECK")) +
        geom_col(width = 0.6, show.legend = FALSE) +
        geom_text(aes(label = sprintf("%.2f", Effective_Rate)), vjust = -0.4, fontface = "bold") +
        scale_fill_manual(values = c("TRUE" = "#c0392b", "FALSE" = "#3498db")) +
        expand_limits(y = max(df$Effective_Rate) * 1.2) +
        theme_minimal() +
        labs(x = "", y = "mu_i / e_i", title = "Effective Machine Rates (Red = Bottleneck)")
    })
  })
}

# ==============================================================================
# SUB-MODULE 2: ASSIGNMENT MODEL (HUNGARIAN ALGORITHM)
# ==============================================================================
layout_assign_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      h4("Assignment Model Inputs"),
      radioButtons(
        ns("as_sense"), "Objective:",
        choices = c("Minimize Cost" = "min", "Maximize Profit / Score" = "max"),
        inline = TRUE
      ),
      textInput(
        ns("as_rows"), "Machines / Rows:",
        value = "", placeholder = "e.g., M1, M2, M3"
      ),
      textInput(
        ns("as_cols"), "Locations / Columns:",
        value = "", placeholder = "e.g., Loc A, Loc B, Loc C"
      ),
      textAreaInput(
        ns("as_matrix"), "Cost / Profit Matrix (use M, INF, or - for forbidden cells):",
        value = "", rows = 6,
        placeholder = "10, 15, 20\n12, M, 18\n9, 14, 11"
      ),
      helpText("If the matrix is rectangular, zero-value Dummy rows/columns are added automatically.")
    ),
    mainPanel(
      h4("Assignment Result"),
      tags$p(style = "font-weight:bold; font-size:1.05rem; color:#16a085;", textOutput(ns("as_summary_text"))),
      fluidRow(
        column(6, h5("Optimal Assignment"), tableOutput(ns("as_opt_table"))),
        column(6, h5("Greedy vs. Hungarian Comparison"), tableOutput(ns("as_compare_table")))
      ),
      plotOutput(ns("as_heatmap"), height = "270px"),
      hr(),
      h4("Step-by-Step Hungarian Method Trace"),
      uiOutput(ns("as_steps_ui"))
    )
  )
}

layout_assign_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    as_res <- reactive({
      validate(need(
        nzchar(trimws(input$as_rows)) && nzchar(trimws(input$as_cols)) && nzchar(trimws(input$as_matrix)),
        "Enter row labels, column labels, and the cost/profit matrix to solve."
      ))
      rnames <- fl_parse_labels(input$as_rows)
      cnames <- fl_parse_labels(input$as_cols)
      nr <- length(rnames); nc <- length(cnames)
      validate(need(nr >= 2 && nc >= 2, "Enter at least 2 rows and 2 columns."))
      
      parsed <- fl_parse_cost_with_M(input$as_matrix, nr, nc)
      orig_mat <- parsed$mat
      mmask <- parsed$m_mask
      
      n <- max(nr, nc)
      if (nr < n) {
        add_r <- n - nr
        orig_mat <- rbind(orig_mat, matrix(0, nrow = add_r, ncol = nc))
        mmask <- rbind(mmask, matrix(FALSE, nrow = add_r, ncol = nc))
        rnames <- c(rnames, paste0("Dummy Row ", seq_len(add_r)))
      }
      if (nc < n) {
        add_c <- n - nc
        orig_mat <- cbind(orig_mat, matrix(0, nrow = n, ncol = add_c))
        mmask <- cbind(mmask, matrix(FALSE, nrow = n, ncol = add_c))
        cnames <- c(cnames, paste0("Dummy Col ", seq_len(add_c)))
      }
      
      validate(need(any(!mmask), "Matrix has no feasible (finite) entries."))
      
      sense <- input$as_sense
      if (sense == "max") {
        max_fin <- max(orig_mat[!mmask])
        work_mat <- matrix(0, nrow = n, ncol = n)
        work_mat[!mmask] <- max_fin - orig_mat[!mmask]
      } else {
        work_mat <- orig_mat
      }
      
      hung <- fl_hungarian_solve(work_mat, orig_mat, mmask, rnames, cnames, sense = sense)
      
      # Greedy baseline
      g_mat <- orig_mat
      g_mat[mmask] <- if (sense == "min") Inf else -Inf
      g_r_used <- logical(n); g_c_used <- logical(n)
      g_val <- 0
      g_feasible <- TRUE
      for (step in seq_len(n)) {
        cand <- g_mat
        cand[g_r_used, ] <- if (sense == "min") Inf else -Inf
        cand[, g_c_used] <- if (sense == "min") Inf else -Inf
        if (all(is.infinite(cand))) {
          g_feasible <- FALSE
          break
        }
        target <- if (sense == "min") min(cand) else max(cand)
        pos <- which(cand == target, arr.ind = TRUE)[1, ]
        g_r_used[pos[1]] <- TRUE
        g_c_used[pos[2]] <- TRUE
        g_val <- g_val + orig_mat[pos[1], pos[2]]
      }
      
      opt_df <- data.frame(
        Row = rnames,
        Assigned_Col = cnames[hung$assignment],
        Value = round(orig_mat[cbind(seq_len(n), hung$assignment)], 2),
        stringsAsFactors = FALSE
      )
      opt_df <- rbind(opt_df, data.frame(Row = "TOTAL", Assigned_Col = "", Value = round(hung$opt_val, 2), stringsAsFactors = FALSE))
      
      diff_val <- if (sense == "min") g_val - hung$opt_val else hung$opt_val - g_val
      cmp_df <- data.frame(
        Method = c("Greedy Heuristic", "Hungarian Algorithm (Optimal)",
                   if (sense == "min") "Savings vs. Greedy" else "Gain vs. Greedy"),
        Total = c(
          if (g_feasible) sprintf("%.2f", g_val) else "Infeasible",
          sprintf("%.2f", hung$opt_val),
          if (g_feasible) sprintf("%.2f", diff_val) else "—"
        ),
        stringsAsFactors = FALSE
      )
      
      heat_df <- expand.grid(i = seq_len(n), j = seq_len(n))
      heat_df$Row <- factor(rnames[heat_df$i], levels = rev(rnames))
      heat_df$Col <- factor(cnames[heat_df$j], levels = cnames)
      heat_df$IsM <- mmask[cbind(heat_df$i, heat_df$j)]
      heat_df$Label <- ifelse(heat_df$IsM, "M", as.character(round(orig_mat[cbind(heat_df$i, heat_df$j)], 2)))
      heat_df$Assigned <- heat_df$j == hung$assignment[heat_df$i]
      
      list(hung = hung, opt_df = opt_df, cmp_df = cmp_df, rnames = rnames, cnames = cnames,
           heat_df = heat_df, sense = sense)
    })
    
    output$as_summary_text <- renderText({
      r <- as_res()
      lbl <- if (r$sense == "min") "Optimal Minimum Cost" else "Optimal Maximum Value"
      sprintf("%s = %.2f (Verified via lpSolve::lp.assign = %.2f)", lbl, r$hung$opt_val, r$hung$lp_val)
    })
    output$as_opt_table <- renderTable({ as_res()$opt_df }, digits = 2, rownames = FALSE)
    output$as_compare_table <- renderTable({ as_res()$cmp_df }, rownames = FALSE)
    output$as_heatmap <- renderPlot({
      df <- as_res()$heat_df
      ggplot(df, aes(x = Col, y = Row, fill = Assigned)) +
        geom_tile(color = "white", linewidth = 0.8) +
        geom_text(aes(label = Label), fontface = "bold", size = 4) +
        scale_fill_manual(values = c("TRUE" = "#1abc9c", "FALSE" = "#ecf0f1"), guide = "none") +
        theme_minimal() +
        labs(title = "Optimal Assignment Matrix (Green = Assigned)", x = "Columns", y = "Rows")
    })
    output$as_steps_ui <- renderUI({
      r <- as_res()
      cards <- lapply(r$hung$steps, function(st) {
        tags$div(
          style = "margin-bottom:14px; padding:10px 14px; border-left:4px solid #16a085; background:#fbfcfc;",
          tags$h5(style = "margin-top:0;", st$title),
          tags$p(style = "font-size:0.88rem; color:#566573;", st$note),
          fl_matrix_to_html(st$mat, r$rnames, r$cnames, highlight = st$hl,
                            extra_row = st$extra_row, extra_col = st$extra_col)
        )
      })
      do.call(tagList, cards)
    })
  })
}

# ==============================================================================
# SUB-MODULE 3: CRAFT (PAIRWISE EXCHANGE) & COMPOSITE SHAPE CENTROID
# ==============================================================================
layout_craft_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel(
      "CRAFT (Pairwise Exchange)",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("CRAFT Inputs"),
          helpText("Minimizes TC = sum(u_ij * v_ij * d_ij) using rectilinear centroid distances and pairwise centroid swaps."),
          textInput(
            ns("cc_depts"), "Departments:",
            value = "", placeholder = "e.g., A, B, C, D"
          ),
          textAreaInput(
            ns("cc_coords"), "Initial Centroids (x, y — one row per dept):",
            value = "", rows = 5,
            placeholder = "10, 20\n30, 20\n10, 5\n30, 5"
          ),
          textAreaInput(
            ns("cc_trips"), "Flow / Trips Matrix (v_ij):",
            value = "", rows = 5,
            placeholder = "0, 5, 10, 2\n3, 0, 4, 6\n8, 1, 0, 5\n2, 4, 2, 0"
          ),
          checkboxInput(ns("cc_use_umat"), "Use custom unit-cost matrix (u_ij)", value = FALSE),
          conditionalPanel(
            condition = "input.cc_use_umat == false",
            ns = ns,
            numericInput(ns("cc_unit_cost"), "Scalar Unit Cost per Distance (u):", value = 1, min = 0.0001, step = 0.5)
          ),
          conditionalPanel(
            condition = "input.cc_use_umat == true",
            ns = ns,
            textAreaInput(
              ns("cc_umat"), "Unit Cost Matrix (u_ij):",
              value = "", rows = 4,
              placeholder = "0, 1, 1, 1\n1, 0, 1, 1\n1, 1, 0, 1\n1, 1, 1, 0"
            )
          ),
          checkboxInput(ns("cc_enforce_adj"), "Restrict swaps to adjacent or equal-area pairs", value = FALSE),
          conditionalPanel(
            condition = "input.cc_enforce_adj == true",
            ns = ns,
            textInput(ns("cc_areas"), "Areas (comma-separated):", value = "", placeholder = "e.g., 100, 100, 150, 200"),
            textInput(ns("cc_adj"), "Adjacent Pairs (hyphen-separated):", value = "", placeholder = "e.g., A-B, A-C, B-D, C-D")
          )
        ),
        mainPanel(
          tags$p(style = "font-weight:bold; font-size:1.05rem; color:#16a085;", textOutput(ns("cc_summary_text"))),
          helpText("Note: Swapping centroids predicts the new cost. If unequal-area departments change shape (e.g., L-shape), recompute exact centroids using the Composite Centroid tab."),
          plotOutput(ns("cc_plot"), height = "320px"),
          fluidRow(
            column(6, h5("Iteration History"), tableOutput(ns("cc_iter_table"))),
            column(6,
                   h5("Inspect Iteration Swaps"),
                   uiOutput(ns("cc_iter_picker")),
                   tableOutput(ns("cc_eval_table")))
          ),
          hr(),
          fluidRow(
            column(6, h5("Final Rectilinear Distance Matrix"), tableOutput(ns("cc_dist_table"))),
            column(6, h5("Final Weighted Flow x Distance Matrix"), tableOutput(ns("cc_cost_table")))
          ),
          h5("Initial vs. Final Centroids"),
          tableOutput(ns("cc_final_table"))
        )
      )
    ),
    
    # ---- TAB 2: Composite Shape Centroid Calculator (Area-Weighted Average) ----
    tabPanel(
      "Composite Centroid",
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Composite Shape Inputs"),
          helpText("Computes x_bar = sum(A_k * x_k) / sum(A_k), y_bar = sum(A_k * y_k) / sum(A_k)."),
          radioButtons(
            ns("cmp_mode"), "Input Format:",
            choices = c("Rectangles (Name, xmin, xmax, ymin, ymax)" = "rect",
                        "Area & Center (Name, Area, x_k, y_k)" = "area"),
            inline = FALSE
          ),
          textAreaInput(
            ns("cmp_data"), "Pieces (one per line):",
            value = "", rows = 6,
            placeholder = "Piece1, 0, 4, 0, 3\nPiece2, 4, 6, 2, 5"
          )
        ),
        mainPanel(
          tags$p(style = "font-weight:bold; font-size:1.05rem; color:#16a085;", textOutput(ns("cmp_summary_text"))),
          tableOutput(ns("cmp_table")),
          plotOutput(ns("cmp_plot"), height = "320px")
        )
      )
    )
  )
}

layout_craft_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    calc_rect_d <- function(pts) {
      n <- nrow(pts)
      d <- matrix(0, n, n, dimnames = list(rownames(pts), rownames(pts)))
      for (i in seq_len(n)) {
        for (j in seq_len(n)) {
          d[i, j] <- abs(pts[i, 1] - pts[j, 1]) + abs(pts[i, 2] - pts[j, 2])
        }
      }
      d
    }
    
    cc_res <- reactive({
      validate(need(
        nzchar(trimws(input$cc_depts)) && nzchar(trimws(input$cc_coords)) && nzchar(trimws(input$cc_trips)),
        "Enter departments, initial centroids, and flow matrix to run CRAFT."
      ))
      depts <- fl_parse_labels(input$cc_depts)
      n <- length(depts)
      validate(need(n >= 2, "Enter at least 2 departments."))
      pts <- fl_parse_num_matrix(input$cc_coords, n, 2, "Coordinates")
      rownames(pts) <- depts
      trips <- fl_parse_num_matrix(input$cc_trips, n, n, "Flow / trips matrix")
      
      if (isTRUE(input$cc_use_umat)) {
        validate(need(nzchar(trimws(input$cc_umat)), "Enter the unit-cost matrix (u_ij)."))
        umat <- fl_parse_num_matrix(input$cc_umat, n, n, "Unit cost matrix")
      } else {
        uc <- input$cc_unit_cost
        validate(need(!is.na(uc) && uc > 0, "Scalar unit cost must be positive."))
        umat <- matrix(uc, nrow = n, ncol = n)
      }
      
      areas <- suppressWarnings(as.numeric(fl_parse_labels(input$cc_areas)))
      adj_mat <- matrix(FALSE, n, n)
      if (isTRUE(input$cc_enforce_adj)) {
        toks <- fl_parse_labels(input$cc_adj)
        for (tk in toks) {
          ab <- trimws(unlist(strsplit(tk, "-")))
          if (length(ab) == 2 && all(ab %in% depts)) {
            ia <- match(ab[1], depts); ib <- match(ab[2], depts)
            adj_mat[ia, ib] <- TRUE; adj_mat[ib, ia] <- TRUE
          }
        }
      }
      
      eval_cost_mat <- function(p) umat * trips * calc_rect_d(p)
      cur_pts <- pts
      cur_cost <- sum(eval_cost_mat(cur_pts))
      history <- list(data.frame(Iter = 0, Swap = "Initial", Total_Cost = round(cur_cost, 2), Saving = 0, stringsAsFactors = FALSE))
      iter_cands <- list()
      
      for (it in seq_len(30)) {
        best_cost <- cur_cost
        best_swap <- NULL
        best_pts <- cur_pts
        cands <- list()
        k <- 1
        for (i in 1:(n - 1)) {
          for (j in (i + 1):n) {
            allowed <- TRUE
            reason <- "allowed"
            if (isTRUE(input$cc_enforce_adj)) {
              eq_a <- (length(areas) == n && !any(is.na(areas)) && abs(areas[i] - areas[j]) < 1e-8)
              if (!adj_mat[i, j] && !eq_a) {
                allowed <- FALSE
                reason <- "Not adjacent & unequal area"
              } else {
                reason <- if (adj_mat[i, j]) "adjacent" else "equal area"
              }
            }
            if (allowed) {
              tp <- cur_pts
              tp[c(i, j), ] <- tp[c(j, i), ]
              tc <- sum(eval_cost_mat(tp))
              cands[[k]] <- data.frame(
                Pair = paste0(depts[i], "-", depts[j]),
                Status = reason,
                Predicted_Cost = round(tc, 2),
                Change = round(tc - cur_cost, 2),
                stringsAsFactors = FALSE
              )
              if (tc < best_cost - 1e-6) {
                best_cost <- tc
                best_swap <- paste0(depts[i], " <-> ", depts[j])
                best_pts <- tp
              }
            } else {
              cands[[k]] <- data.frame(
                Pair = paste0(depts[i], "-", depts[j]),
                Status = reason,
                Predicted_Cost = NA_real_,
                Change = NA_real_,
                stringsAsFactors = FALSE
              )
            }
            k <- k + 1
          }
        }
        iter_cands[[it]] <- do.call(rbind, cands)
        if (is.null(best_swap)) break
        sav <- cur_cost - best_cost
        cur_pts <- best_pts
        cur_cost <- best_cost
        history[[it + 1]] <- data.frame(Iter = it, Swap = best_swap, Total_Cost = round(cur_cost, 2), Saving = round(sav, 2), stringsAsFactors = FALSE)
      }
      
      list(
        init_pts = pts, final_pts = cur_pts,
        init_cost = sum(eval_cost_mat(pts)), final_cost = cur_cost,
        final_dmat = calc_rect_d(cur_pts), final_cmat = eval_cost_mat(cur_pts),
        hist_df = do.call(rbind, history), iter_cands = iter_cands, depts = depts
      )
    })
    
    output$cc_iter_picker <- renderUI({
      r <- cc_res()
      choices <- seq_along(r$iter_cands)
      names(choices) <- paste("Iteration", choices)
      selectInput(session$ns("cc_view_iter"), label = NULL, choices = choices, selected = 1)
    })
    
    output$cc_summary_text <- renderText({
      r <- cc_res()
      pct <- if (r$init_cost > 0) (r$init_cost - r$final_cost) / r$init_cost * 100 else 0
      sprintf("Initial Cost = %.2f -> Final Predicted Cost = %.2f (Reduction = %.2f%%)",
              r$init_cost, r$final_cost, pct)
    })
    output$cc_iter_table <- renderTable({ cc_res()$hist_df }, digits = 2, rownames = FALSE)
    output$cc_eval_table <- renderTable({
      r <- cc_res()
      idx <- suppressWarnings(as.integer(input$cc_view_iter))
      if (is.na(idx) || idx < 1 || idx > length(r$iter_cands)) idx <- 1
      r$iter_cands[[idx]]
    }, digits = 2, na = "—", rownames = FALSE)
    output$cc_dist_table <- renderTable({
      r <- cc_res()
      cbind(Dept = r$depts, as.data.frame(round(r$final_dmat, 2)))
    }, digits = 2, rownames = FALSE)
    output$cc_cost_table <- renderTable({
      r <- cc_res()
      m <- round(r$final_cmat, 2)
      df <- cbind(From = r$depts, as.data.frame(m), Total = round(rowSums(m), 2))
      tr <- data.frame(From = "Total", stringsAsFactors = FALSE)
      for (j in seq_along(r$depts)) tr[[r$depts[j]]] <- round(sum(m[, j]), 2)
      tr$Total <- round(r$final_cost, 2)
      rbind(df, tr)
    }, digits = 2, rownames = FALSE)
    output$cc_final_table <- renderTable({
      r <- cc_res()
      data.frame(
        Dept = r$depts,
        Initial_X = r$init_pts[, 1], Initial_Y = r$init_pts[, 2],
        Final_X = r$final_pts[, 1], Final_Y = r$final_pts[, 2],
        stringsAsFactors = FALSE
      )
    }, digits = 2, rownames = FALSE)
    output$cc_plot <- renderPlot({
      r <- cc_res()
      df <- data.frame(Dept = r$depts, x = r$final_pts[, 1], y = r$final_pts[, 2])
      ggplot(df, aes(x = x, y = y)) +
        geom_point(color = "#16a085", size = 8, alpha = 0.85) +
        geom_text(aes(label = Dept), color = "white", fontface = "bold", size = 4) +
        geom_text(aes(label = sprintf("(%.2f, %.2f)", x, y)), vjust = -1.6, size = 3.4) +
        theme_minimal() +
        labs(title = sprintf("Final Department Centroids (Total Cost = %.2f)", r$final_cost), x = "X", y = "Y")
    })
    
    # ---- TAB 2: Composite Shape Centroid ----
    cmp_res <- reactive({
      validate(need(nzchar(trimws(input$cmp_data)), "Enter rectangular pieces or areas/centers to compute the composite centroid."))
      lines <- fl_nonempty_lines(input$cmp_data)
      validate(need(length(lines) >= 1, "Enter at least 1 piece."))
      if (input$cmp_mode == "rect") {
        rows <- lapply(seq_along(lines), function(k) {
          ps <- fl_split_line(lines[k])
          validate(need(length(ps) == 5, sprintf("Line %d must be: Name, xmin, xmax, ymin, ymax", k)))
          nums <- suppressWarnings(as.numeric(ps[2:5]))
          validate(need(!any(is.na(nums)) && nums[2] > nums[1] && nums[4] > nums[3],
                        sprintf("Line %d requires numeric bounds with xmax > xmin and ymax > ymin.", k)))
          area <- (nums[2] - nums[1]) * (nums[4] - nums[3])
          cx <- (nums[1] + nums[2]) / 2
          cy <- (nums[3] + nums[4]) / 2
          data.frame(Piece = ps[1], xmin = nums[1], xmax = nums[2], ymin = nums[3], ymax = nums[4],
                     Area = area, x_k = cx, y_k = cy, stringsAsFactors = FALSE)
        })
        df <- do.call(rbind, rows)
      } else {
        rows <- lapply(seq_along(lines), function(k) {
          ps <- fl_split_line(lines[k])
          validate(need(length(ps) == 4, sprintf("Line %d must be: Name, Area, x_k, y_k", k)))
          nums <- suppressWarnings(as.numeric(ps[2:4]))
          validate(need(!any(is.na(nums)) && nums[1] > 0, sprintf("Line %d requires positive Area and numeric coordinates.", k)))
          data.frame(Piece = ps[1], Area = nums[1], x_k = nums[2], y_k = nums[3], stringsAsFactors = FALSE)
        })
        df <- do.call(rbind, rows)
      }
      tot_a <- sum(df$Area)
      bx <- sum(df$Area * df$x_k) / tot_a
      by <- sum(df$Area * df$y_k) / tot_a
      df$A_times_x <- round(df$Area * df$x_k, 4)
      df$A_times_y <- round(df$Area * df$y_k, 4)
      list(df = df, tot_a = tot_a, bx = bx, by = by, mode = input$cmp_mode)
    })
    
    output$cmp_summary_text <- renderText({
      r <- cmp_res()
      sprintf("Total Area = %.2f | Composite Centroid = (%.4f, %.4f)", r$tot_a, r$bx, r$by)
    })
    output$cmp_table <- renderTable({ cmp_res()$df }, digits = 3, rownames = FALSE)
    output$cmp_plot <- renderPlot({
      r <- cmp_res()
      cent_df <- data.frame(x = r$bx, y = r$by, lbl = sprintf("Centroid (%.2f, %.2f)", r$bx, r$by))
      if (r$mode == "rect") {
        ggplot(r$df) +
          geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Piece),
                    color = "#2c3e50", linewidth = 0.8, alpha = 0.55) +
          geom_point(aes(x = x_k, y = y_k), color = "#2980b9", size = 3, shape = 15) +
          geom_point(data = cent_df, aes(x = x, y = y), color = "#c0392b", size = 5, shape = 19) +
          geom_text(data = cent_df, aes(x = x, y = y, label = lbl), vjust = -1.2, color = "#c0392b", fontface = "bold") +
          coord_equal() +
          theme_minimal() +
          labs(title = "Composite Shape Pieces & Area-Weighted Centroid", x = "X", y = "Y")
      } else {
        ggplot(r$df, aes(x = x_k, y = y_k)) +
          geom_point(aes(size = Area), color = "#2980b9", alpha = 0.7) +
          geom_text(aes(label = Piece), vjust = -1.2, size = 3.5) +
          geom_point(data = cent_df, aes(x = x, y = y), color = "#c0392b", size = 5, shape = 8, stroke = 1.4) +
          geom_text(data = cent_df, aes(x = x, y = y, label = lbl), vjust = 1.8, color = "#c0392b", fontface = "bold") +
          scale_size_continuous(range = c(3, 10)) +
          theme_minimal() +
          labs(title = "Piece Centers & Composite Centroid", x = "X", y = "Y")
      }
    })
  })
}