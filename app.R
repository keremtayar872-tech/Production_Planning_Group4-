# app.R
library(shiny)
library(bslib)
library(readxl)
library(ggplot2)
library(forecast)
library(lpSolve)

source("R/learnin_curve.R")          # Ödev 1
source("R/utils_forecasting.R")      # Ödev 2
source("R/mod_stationary.R")
source("R/mod_trend.R")
source("R/mod_seasonal.R")
source("R/mod_box_jenkins.R")

source("R/utils_aggregate.R")        # Ödev 3: Toplu Planlama
source("R/mod_agg_heuristic.R")      # Ödev 3: Heuristic Plans
source("R/mod_agg_lp.R")             # Ödev 3: LP Model
source("R/mod_agg_transport.R")      # Ödev 3: Transportation Method
source("R/mod_agg_disagg.R")         # Ödev 3: Disaggregation (Square-Root Rule)

source("R/mod_facility_layout.R")    # Ödev 4: Facility Layout
source("R/mod_facility_location.R")  # Ödev 4: Facility Location

source("R/mod_inventory_planning.R") # Ödev 5: Inventory Planning

ui <- navbarPage(
  title = "Production Planning & Control",
  theme = bs_theme(bootswatch = "flatly"),
  
  tabPanel("Learning Curve", learnin_curve_ui("lc_1")),
  
  navbarMenu("Forecasting",
             tabPanel("Stationary Series", stationary_ui("stat_1")),
             tabPanel("Trend Series (Holt)", trend_ui("trend_1")),
             tabPanel("Seasonal Series (Winters)", seasonal_ui("seas_1")),
             tabPanel("Box-Jenkins (ARIMA)", box_jenkins_ui("bj_1"))
  ),
  
  navbarMenu("Aggregate Planning",
             tabPanel("Heuristic Plans", agg_heuristic_ui("agg_heur_1")),
             tabPanel("Linear Programming (LP)", agg_lp_ui("agg_lp_1")),
             tabPanel("Transportation Method", agg_transport_ui("agg_trans_1")),
             tabPanel("Disaggregation (Square-Root Rule)", agg_disagg_ui("agg_disagg_1"))
  ),
  
  navbarMenu("Facility Layout",
             tabPanel("From-To Chart", layout_fromto_ui("lay_fromto")),
             tabPanel("Assignment Model (Hungarian)", layout_assign_ui("lay_assign")),
             tabPanel("Pairwise Exchange (CRAFT)", layout_craft_ui("lay_craft"))
  ),
  
  navbarMenu("Facility Location",
             tabPanel("Weighted Factor & Break-Even", loc_wf_be_ui("loc_wf_be")),
             tabPanel("Load-Distance & Centre of Gravity", loc_ld_cog_ui("loc_ld_cog")),
             tabPanel("Single New Facility", loc_single_ui("loc_single"))
  ),
  
  navbarMenu("Inventory Planning",
             tabPanel("ABC Analysis", inv_abc_ui("inv_abc")),
             tabPanel("EOQ & Reorder Point", inv_eoq_ui("inv_eoq")),
             tabPanel("Production Lot Size (EPQ)", inv_epq_ui("inv_epq")),
             tabPanel("All-Units Quantity Discount", inv_discount_ui("inv_disc")),
             tabPanel("Single Period (Newsvendor)", inv_newsvendor_ui("inv_nv"))
  )
)

server <- function(input, output, session) {
  learnin_curve_server("lc_1")
  stationary_server("stat_1")
  trend_server("trend_1")
  seasonal_server("seas_1")
  box_jenkins_server("bj_1")
  
  agg_heuristic_server("agg_heur_1")
  agg_lp_server("agg_lp_1")
  agg_transport_server("agg_trans_1")
  agg_disagg_server("agg_disagg_1")
  
  layout_fromto_server("lay_fromto")
  layout_assign_server("lay_assign")
  layout_craft_server("lay_craft")
  
  loc_wf_be_server("loc_wf_be")
  loc_ld_cog_server("loc_ld_cog")
  loc_single_server("loc_single")
  
  inv_abc_server("inv_abc")
  inv_eoq_server("inv_eoq")
  inv_epq_server("inv_epq")
  inv_discount_server("inv_disc")
  inv_newsvendor_server("inv_nv")
}

shinyApp(ui, server)