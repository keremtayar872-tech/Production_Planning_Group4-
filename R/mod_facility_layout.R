# R/mod_facility_layout.R
library(shiny)
library(ggplot2)
library(lpSolve)

# Helper to parse comma-separated numeric matrix
parse_num_matrix <- function(txt, n_rows = NULL, n_cols = NULL) {
  lines <- trimws(unlist(strsplit(txt, "\n")))
  lines <- lines[lines != ""]
  mat_list <- lapply(lines, function(line) {
    vals <- trimws(unlist(strsplit(line, ",")))
    as.numeric(vals)
  })
  mat <- do.call(rbind, mat_list)
  if (!is.null(n_rows) && nrow(mat) != n_rows) stop("Row count mismatch in matrix input.")
  if (!is.null(n_cols) && ncol(mat) != n_cols) stop("Column count mismatch in matrix input.")
  if (any(is.na(mat))) stop("Matrix contains non-numeric or missing values.")
  return(mat)
}

# ==============================================================================
# SUB-MODULE 1: FROM-TO CHART
# ==============================================================================
layout_fromto_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        h4("From-To Chart Inputs"),
        textInput(ns("depts"), "Department Names (comma-separated):", value = "Dept A, Dept B, Dept C, Dept D"),
        numericInput(ns("unit_cost"), "Cost per Unit Distance ($):", value = 2, min = 0.01, step = 0.5),
        numericInput(ns("top_k"), "Highlight Top N Largest Cells:", value = 3, min = 1, max = 20, step = 1),
        hr(),
        textAreaInput(
          ns("trips_mat"),
          "Trips Matrix (rows = From, cols = To):",
          value = "0, 40, 15, 25\n30, 0, 50, 10\n20, 35, 0, 45\n10, 20, 30, 0",
          rows = 5
        ),
        textAreaInput(
          ns("dist_mat"),
          "Distance Matrix (rows = From, cols = To):",
          value = "0, 10, 25, 15\n10, 0, 15, 20\n25, 15, 0, 10\n15, 20, 10, 0",
          rows = 5
        )
      ),
      mainPanel(
        h4("Cost Matrix (Trips × Distance × Unit Cost)"),
        p("Largest cost cells are highlighted in amber/red. Row and column totals are included."),
        uiOutput(ns("cost_matrix_html")),
        hr(),
        h4("Summary Metrics"),
        tableOutput(ns("summary_table"))
      )
    )
  )
}

layout_fromto_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fromto_res <- reactive({
      dept_names <- trimws(unlist(strsplit(input$depts, ",")))
      dept_names <- dept_names[dept_names != ""]
      n <- length(dept_names)
      validate(need(n >= 2, "Please enter at least 2 departments."))
      
      trips <- tryCatch(parse_num_matrix(input$trips_mat, n, n), error = function(e) NULL)
      dists <- tryCatch(parse_num_matrix(input$dist_mat, n, n), error = function(e) NULL)
      validate(
        need(!is.null(trips), "Trips matrix must be an N x N numeric comma-separated matrix matching the number of departments."),
        need(!is.null(dists), "Distance matrix must be an N x N numeric comma-separated matrix matching the number of departments.")
      )
      
      cost_mat <- trips * dists * input$unit_cost
      rownames(cost_mat) <- dept_names
      colnames(cost_mat) <- dept_names
      
      row_totals <- rowSums(cost_mat)
      col_totals <- colSums(cost_mat)
      grand_total <- sum(cost_mat)
      
      # Identify threshold for top K largest cells
      positive_vals <- sort(as.numeric(cost_mat[cost_mat > 0]), decreasing = TRUE)
      k <- min(input$top_k, length(positive_vals))
      threshold <- if (k > 0) positive_vals[k] else Inf
      
      list(
        dept_names = dept_names,
        cost_mat = cost_mat,
        row_totals = row_totals,
        col_totals = col_totals,
        grand_total = grand_total,
        threshold = threshold
      )
    })
    
    output$cost_matrix_html <- renderUI({
      res <- fromto_res()
      mat <- res$cost_mat
      depts <- res$dept_names
      n <- length(depts)
      thresh <- res$threshold
      
      header_cells <- lapply(c("From \\ To", depts, "Row Total"), function(h) {
        tags$th(style = "background-color: #2c3e50; color: white; text-align: center; padding: 8px;", h)
      })
      
      body_rows <- lapply(1:n, function(i) {
        row_cells <- lapply(1:n, function(j) {
          val <- mat[i, j]
          is_top <- (val >= thresh && val > 0)
          cell_style <- if (is_top) {
            "background-color: #f8d7da; color: #721c24; font-weight: bold; text-align: right; padding: 8px;"
          } else {
            "text-align: right; padding: 8px;"
          }
          tags$td(style = cell_style, sprintf("%.2f", val))
        })
        tags$tr(
          tags$th(style = "background-color: #ecf0f1; padding: 8px;", depts[i]),
          row_cells,
          tags$td(style = "background-color: #f4f6f7; font-weight: bold; text-align: right; padding: 8px;", sprintf("%.2f", res$row_totals[i]))
        )
      })
      
      footer_cells <- c(
        list(tags$th(style = "background-color: #ecf0f1; padding: 8px;", "Column Total")),
        lapply(1:n, function(j) {
          tags$td(style = "background-color: #f4f6f7; font-weight: bold; text-align: right; padding: 8px;", sprintf("%.2f", res$col_totals[j]))
        }),
        list(tags$td(style = "background-color: #d4edda; color: #155724; font-weight: bold; text-align: right; padding: 8px;", sprintf("%.2f", res$grand_total)))
      )
      
      tags$table(
        class = "table table-bordered",
        style = "width: 100%; border-collapse: collapse;",
        tags$thead(tags$tr(header_cells)),
        tags$tbody(body_rows, tags$tr(footer_cells))
      )
    })
    
    output$summary_table <- renderTable({
      res <- fromto_res()
      data.frame(
        Metric = c("Number of Departments", "Cost per Unit Distance ($)", "Total Material Handling Cost ($)"),
        Value = c(length(res$dept_names), input$unit_cost, round(res$grand_total, 2))
      )
    }, digits = 2)
  })
}

# ==============================================================================
# SUB-MODULE 2: ASSIGNMENT MODEL (HUNGARIAN METHOD)
# ==============================================================================
layout_assign_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        h4("Machine-to-Location Assignment"),
        textInput(ns("machines"), "Machines (comma-separated):", value = "Machine 1, Machine 2, Machine 3"),
        textInput(ns("locations"), "Locations (comma-separated):", value = "Loc A, Loc B, Loc C, Loc D"),
        hr(),
        p("Enter cost matrix (rows = machines, columns = locations). Use 'M' for disallowed pairs. If locations > machines, dummy machines are added automatically."),
        textAreaInput(
          ns("cost_input"),
          "Assignment Cost Matrix:",
          value = "12, 15, M, 18\n10, M, 14, 11\n16, 11, 13, 15",
          rows = 5
        )
      ),
      mainPanel(
        h4("Augmented Cost Matrix (with Dummy Machines if Needed)"),
        tableOutput(ns("aug_matrix_table")),
        hr(),
        h4("Optimal Assignment (Hungarian Method)"),
        tableOutput(ns("opt_assign_table")),
        hr(),
        h4("Total Assignment Cost"),
        tableOutput(ns("total_cost_table"))
      )
    )
  )
}

layout_assign_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    assign_res <- reactive({
      m_names <- trimws(unlist(strsplit(input$machines, ",")))
      m_names <- m_names[m_names != ""]
      l_names <- trimws(unlist(strsplit(input$locations, ",")))
      l_names <- l_names[l_names != ""]
      
      n_m <- length(m_names)
      n_l <- length(l_names)
      validate(
        need(n_m >= 1 && n_l >= 1, "Please enter at least 1 machine and 1 location."),
        need(n_l >= n_m, "Number of locations must be greater than or equal to number of machines.")
      )
      
      lines <- trimws(unlist(strsplit(input$cost_input, "\n")))
      lines <- lines[lines != ""]
      validate(need(length(lines) == n_m, sprintf("Expected %d rows in cost matrix (one per machine).", n_m)))
      
      BIG_M <- 1e7
      raw_display <- matrix("", nrow = n_m, ncol = n_l)
      num_mat <- matrix(0, nrow = n_m, ncol = n_l)
      
      for (i in 1:n_m) {
        vals <- trimws(unlist(strsplit(lines[i], ",")))
        validate(need(length(vals) == n_l, sprintf("Row %d must have %d comma-separated values.", i, n_l)))
        for (j in 1:n_l) {
          if (toupper(vals[j]) %in% c("M", "INF", "NA", "X")) {
            raw_display[i, j] <- "M (Prohibited)"
            num_mat[i, j] <- BIG_M
          } else {
            v <- suppressWarnings(as.numeric(vals[j]))
            validate(need(!is.na(v), sprintf("Invalid entry '%s' at row %d, col %d.", vals[j], i, j)))
            raw_display[i, j] <- as.character(v)
            num_mat[i, j] <- v
          }
        }
      }
      
      # Add dummy machines if locations > machines
      n_dummy <- n_l - n_m
      aug_m_names <- m_names
      if (n_dummy > 0) {
        dummy_names <- paste0("Dummy_Machine_", 1:n_dummy)
        aug_m_names <- c(m_names, dummy_names)
        num_mat <- rbind(num_mat, matrix(0, nrow = n_dummy, ncol = n_l))
        raw_display <- rbind(raw_display, matrix("0 (Dummy)", nrow = n_dummy, ncol = n_l))
      }
      
      rownames(raw_display) <- aug_m_names
      colnames(raw_display) <- l_names
      
      sol <- lpSolve::lp.assign(num_mat, direction = "min")
      assign_mat <- sol$solution
      
      # Build assignment summary
      assigned_loc <- character(n_l)
      pair_cost <- numeric(n_l)
      pair_type <- character(n_l)
      feasible <- TRUE
      
      for (i in 1:n_l) {
        j <- which.max(assign_mat[i, ])
        assigned_loc[i] <- l_names[j]
        c_val <- num_mat[i, j]
        if (c_val >= BIG_M) {
          feasible <- FALSE
          pair_cost[i] <- NA
          pair_type[i] <- "Infeasible (Prohibited M)"
        } else {
          pair_cost[i] <- c_val
          pair_type[i] <- if (i > n_m) "Dummy Machine (Location Unassigned)" else "Assigned"
        }
      }
      
      validate(need(feasible, "No feasible assignment exists given the prohibited (M) pairs!"))
      
      opt_df <- data.frame(
        Machine = aug_m_names,
        Assigned_Location = assigned_loc,
        Cost = pair_cost,
        Status = pair_type
      )
      
      list(
        aug_display = as.data.frame(raw_display),
        opt_df = opt_df,
        total_cost = sum(pair_cost, na.rm = TRUE)
      )
    })
    
    output$aug_matrix_table <- renderTable({
      assign_res()$aug_display
    }, rownames = TRUE)
    
    output$opt_assign_table <- renderTable({
      assign_res()$opt_df
    }, digits = 2)
    
    output$total_cost_table <- renderTable({
      res <- assign_res()
      data.frame(
        Metric = "Optimal Total Assignment Cost ($)",
        Value = round(res$total_cost, 2)
      )
    }, digits = 2)
  })
}

# ==============================================================================
# SUB-MODULE 3: PAIRWISE EXCHANGE (CRAFT IDEA)
# ==============================================================================
layout_craft_ui <- function(id) {
  ns <- NS(id)
  tagList(
    sidebarLayout(
      sidebarPanel(
        h4("CRAFT Pairwise Exchange Inputs"),
        p("Enter department centroids (Department, X, Y) and the flow matrix. Uses rectilinear distance."),
        textAreaInput(
          ns("centroids_input"),
          "Department Centroids (Dept, X, Y):",
          value = "Dept A, 10, 20\nDept B, 30, 20\nDept C, 10, 10\nDept D, 30, 10",
          rows = 5
        ),
        textAreaInput(
          ns("flow_input"),
          "Flow Matrix (N x N comma-separated):",
          value = "0, 10, 50, 40\n10, 0, 20, 60\n50, 20, 0, 15\n40, 60, 15, 0",
          rows = 5
        ),
        numericInput(ns("unit_cost"), "Unit Transport Cost ($/unit-distance):", value = 1, min = 0.01, step = 0.5)
      ),
      mainPanel(
        h4("Optimization Summary"),
        tableOutput(ns("craft_summary")),
        hr(),
        h4("Initial vs. Final Centroid Locations"),
        fluidRow(
          column(6, tableOutput(ns("coords_table"))),
          column(6, plotOutput(ns("layout_plot"), height = "300px"))
        ),
        hr(),
        h4("All Candidate Pairwise Exchanges per Iteration"),
        tableOutput(ns("iter_table"))
      )
    )
  )
}

layout_craft_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    calc_rect_cost <- function(x, y, flow_mat, u_cost) {
      n <- length(x)
      tot <- 0
      for (i in 1:n) {
        for (j in 1:n) {
          if (i != j && flow_mat[i, j] != 0) {
            d <- abs(x[i] - x[j]) + abs(y[i] - y[j])
            tot <- tot + flow_mat[i, j] * d * u_cost
          }
        }
      }
      return(tot)
    }
    
    craft_res <- reactive({
      c_lines <- trimws(unlist(strsplit(input$centroids_input, "\n")))
      c_lines <- c_lines[c_lines != ""]
      n <- length(c_lines)
      validate(need(n >= 3, "Please enter at least 3 departments for pairwise exchange."))
      
      depts <- character(n)
      init_x <- numeric(n)
      init_y <- numeric(n)
      
      for (i in 1:n) {
        parts <- trimws(unlist(strsplit(c_lines[i], ",")))
        validate(need(length(parts) == 3, sprintf("Centroid line %d must have format: Name, X, Y", i)))
        depts[i] <- parts[1]
        init_x[i] <- as.numeric(parts[2])
        init_y[i] <- as.numeric(parts[3])
      }
      validate(need(!any(is.na(init_x)) && !any(is.na(init_y)), "X and Y coordinates must be numeric."))
      
      flow_mat <- tryCatch(parse_num_matrix(input$flow_input, n, n), error = function(e) NULL)
      validate(need(!is.null(flow_mat), "Flow matrix must be an N x N numeric matrix matching department count."))
      
      u_cost <- input$unit_cost
      curr_x <- init_x
      curr_y <- init_y
      curr_cost <- calc_rect_cost(curr_x, curr_y, flow_mat, u_cost)
      initial_cost <- curr_cost
      
      iter_logs <- list()
      iter <- 1
      max_iter <- 50
      
      while (iter <= max_iter) {
        best_cost <- curr_cost
        best_pair <- NULL
        iter_rows <- list()
        row_counter <- 1
        
        for (i in 1:(n - 1)) {
          for (j in (i + 1):n) {
            cand_x <- curr_x
            cand_y <- curr_y
            cand_x[c(i, j)] <- curr_x[c(j, i)]
            cand_y[c(i, j)] <- curr_y[c(j, i)]
            
            c_cost <- calc_rect_cost(cand_x, cand_y, flow_mat, u_cost)
            diff_cost <- c_cost - curr_cost
            
            iter_rows[[row_counter]] <- data.frame(
              Iteration = iter,
              Candidate_Swap = paste0(depts[i], " <-> ", depts[j]),
              Current_Cost = round(curr_cost, 2),
              Candidate_Cost = round(c_cost, 2),
              Cost_Change = round(diff_cost, 2),
              Action = "",
              stringsAsFactors = FALSE
            )
            row_counter <- row_counter + 1
            
            if (c_cost < best_cost - 1e-9) {
              best_cost <- c_cost
              best_pair <- c(i, j)
            }
          }
        }
        
        iter_df <- do.call(rbind, iter_rows)
        
        if (!is.null(best_pair)) {
          best_label <- paste0(depts[best_pair[1]], " <-> ", depts[best_pair[2]])
          iter_df$Action <- ifelse(iter_df$Candidate_Swap == best_label, "SELECTED (Best Improvement)", "Evaluated")
          iter_logs[[iter]] <- iter_df
          
          # Apply swap
          curr_x[best_pair] <- curr_x[rev(best_pair)]
          curr_y[best_pair] <- curr_y[rev(best_pair)]
          curr_cost <- best_cost
          iter <- iter + 1
        } else {
          iter_df$Action <- "No Improvement (Algorithm Stops)"
          iter_logs[[iter]] <- iter_df
          break
        }
      }
      
      all_iters_df <- do.call(rbind, iter_logs)
      
      coords_df <- data.frame(
        Department = depts,
        Initial_X = init_x,
        Initial_Y = init_y,
        Final_X = curr_x,
        Final_Y = curr_y
      )
      
      reduction_pct <- if (initial_cost > 0) ((initial_cost - curr_cost) / initial_cost) * 100 else 0
      
      summary_df <- data.frame(
        Metric = c("Initial Layout Cost ($)", "Final Layout Cost ($)", "Total Cost Reduction ($)", "Reduction (%)", "Iterations Completed"),
        Value = c(round(initial_cost, 2), round(curr_cost, 2), round(initial_cost - curr_cost, 2), round(reduction_pct, 2), iter)
      )
      
      list(summary_df = summary_df, coords_df = coords_df, all_iters_df = all_iters_df)
    })
    
    output$craft_summary <- renderTable({
      craft_res()$summary_df
    }, digits = 2)
    
    output$coords_table <- renderTable({
      craft_res()$coords_df
    }, digits = 2)
    
    output$iter_table <- renderTable({
      craft_res()$all_iters_df
    }, digits = 2)
    
    output$layout_plot <- renderPlot({
      df <- craft_res()$coords_df
      ggplot(df) +
        geom_point(aes(x = Initial_X, y = Initial_Y, color = "Initial Position"), size = 4, shape = 1) +
        geom_point(aes(x = Final_X, y = Final_Y, color = "Final Position"), size = 4, shape = 16) +
        geom_segment(aes(x = Initial_X, y = Initial_Y, xend = Final_X, yend = Final_Y),
                     arrow = arrow(length = unit(0.2, "cm")), linetype = "dashed", color = "gray50") +
        geom_text(aes(x = Final_X, y = Final_Y, label = Department), vjust = -1, fontface = "bold") +
        scale_color_manual(values = c("Initial Position" = "red", "Final Position" = "blue")) +
        theme_minimal() +
        labs(x = "X Coordinate", y = "Y Coordinate", color = "Stage", title = "CRAFT Centroid Shift")
    })
  })
}