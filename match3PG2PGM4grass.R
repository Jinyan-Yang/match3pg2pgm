library(r3PG)
# ============================================================
# Objective function:
# Find the alphaCx parameter that produces a target WUE
# ============================================================

goal.f <- function(alphaCx_value,climate.in = d_climate){
  
  # ----------------------------------------------------------
  # 1. Set up species initial conditions
  # ----------------------------------------------------------
  
  spc.df <- d_species[1, ]
  
  spc.df$species       <- "annualGrass"
  spc.df$fertility     <- 1
  spc.df$stems_n       <- 10000
  
  # Initial biomass pools (Mg/ha or model units)
  spc.df$biom_stem     <- 0
  spc.df$biom_root     <- 0.1
  spc.df$biom_foliage  <- 0.1
  
  
  # ----------------------------------------------------------
  # 2. Prepare tree/plant size distribution
  # ----------------------------------------------------------
  
  size.df <- prepare_sizeDist(
    size_dist = NULL,
    sp_names  = "annualGrass"
  )
  
  
  # ----------------------------------------------------------
  # 3. Load physiological parameters
  # ----------------------------------------------------------
  
  param.df <- prepare_parameters(
    parameters = NULL,
    sp_names   = "annualGrass"
  )
  
  
  # ----------------------------------------------------------
  # 4. Replace alphaCx parameter
  # ----------------------------------------------------------
  
  param.df$annualGrass[
    param.df$parameter == "alphaCx"
  ] <- alphaCx_value
  
  
  # ----------------------------------------------------------
  # 5. Run 3PG model
  # ----------------------------------------------------------
  
  output <- run_3PG(
    
    site       = d_site,
    species    = spc.df,
    climate    = climate.in,
    thinning   = NULL,
    parameters = param.df,
    size_dist  = size.df,
    
    settings = list(
      light_model   = 1,
      transp_model  = 2,
      phys_model    = 2,
      correct_bias  = 0,
      calculate_d13c = 0
    ),
    
    check_input = TRUE,
    df_out      = TRUE
  )
  
  
  # ----------------------------------------------------------
  # 6. Calculate modeled WUE
  # ----------------------------------------------------------
  # WUE = total GPP / total transpiration
  # units approximately:
  # g C m-2 / mm H2O
  
  gpp_total <- sum(
    output$value[output$variable == "gpp"],
    na.rm = TRUE
  )
  
  transp_total <- sum(
    output$value[output$variable == "transp_veg"],
    na.rm = TRUE
  )
  
  wue_3pg <- gpp_total / transp_total
  
  
  # ----------------------------------------------------------
  # 7. Define target WUE
  # ----------------------------------------------------------
  
  # annual grass WUE from PGM 
  # per = 4
  # mixed = 3.8
  # g m-2 mm-1
  
  wue_target <- 3
  
  
  # ----------------------------------------------------------
  # 8. Objective function
  # ----------------------------------------------------------
  
  error <- (wue_target - wue_3pg)^2
  
  return(error)
}



# ============================================================
# Find optimal alphaCx
# ============================================================

opt <- optimize(
  f        = goal.f,
  interval = c(0.1, 5)
)


# Optimal alphaCx value
opt$minimum


