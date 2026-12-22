##########################################################################
##### One-way Sensitivity Analysis #####
##########################################################################
options(scipen = 999) # disabling scientific notation in R

#Vector of parameter names for OWSA
parameters_OWSA <-    c(
                           "coverage_baseline" ,
                           "intervention_effect",
                           "vaccine_efficacy",
                           "cost_productivity",
                           "cost_total_vaccine",
                           "cost_RIVER_train",
                           "cost_RIVER_comen",
                           "reach_RIVER",
                           "cost_RIVER_hp",
                           "cost_RIVER_mat",
                           "cost_cerv_1",
                           "cost_anal_1",
                           "cost_orop_1",
                           "cost_vulv_1",
                           "cost_vag_1",
                           "cost_pen_1",
                           "cost_cerv_dead",
                           "cost_anal_dead_f",
                           "cost_anal_dead_m",
                           "cost_orop_dead_f",
                           "cost_orop_dead_m",
                           "cost_vulv_dead",
                           "cost_vag_dead",
                           "cost_pen_dead",
                           "cost_follow_cancer",
                           "vpr_cervical",
                           "vpr_anal",
                           "vpr_orop_f",
                           "vpr_orop_m",
                           "vpr_vaginal",
                           "vpr_vulval",
                           "vpr_penile",
                           "disutility_cerv_1",
                           "disutility_cerv_2",
                           "disutility_cerv_3",
                           "disutility_vulv_1",
                           "disutility_vulv_2",
                           "disutility_vulv_3",
                           "disutility_vag_1",
                           "disutility_vag_2",
                           "disutility_vag_3",
                           "disutility_anal_1",
                           "disutility_anal_2",
                           "disutility_anal_3",
                           "disutility_orop_1",
                           "disutility_orop_2",
                           "disutility_orop_3",
                           "disutility_pen_1",
                           "disutility_pen_2",
                           "disutility_pen_3",
                           "disutility_history_cc",
                           "disutility_history_oc",
                           "disutility_history_vac")



##Removing NA values - Turkish Community
valid_owsa_t <- owsa_NL_t[owsa_NL_t$outcome_val != 0, ]

##Removing NA values - Slovakia
valid_owsa_s <- owsa_SL[!is.na(owsa_SL$outcome_val), ]

##Removing NA values - Poland
valid_owsa_p <- owsa_PL[!is.na(owsa_PL$outcome_val), ]

##Removing NA values - Poland
valid_owsa_g <- owsa_GR[!is.na(owsa_GR$outcome_val), ]


#####------------- TORNADO PLOTS---------------------##########

### Tornado plot - Moroccan Community
  p_m  <- owsa_tornado(owsa_NL_m, min_rel_diff = 0.045, return = "plot", col = "full")+ #Plotting top parameters
  labs(title = "One-way Sensitivity Analysis - Moroccan Community",
       y = "Incremental Net Monetary Benefit (INMB)" )+
  theme(plot.title = element_text(size = 14),
        axis.title = element_text(size = 8))
  

### Tornado plot - Turkish Community

plot(
  valid_owsa_t,
  txtsize = 12,
  col = c("full", "bw"),
  facet_scales = c("free_x", "free_y", "free", "fixed"),
  facet_nrow = NULL,
  facet_ncol = NULL,
  size = 1,
  n_x_ticks = 6,
  n_y_ticks = 6,
)

p_t  <- owsa_tornado(valid_owsa_t, min_rel_diff = 0.035, return = "plot", col = "full")+ #Plotting top parameters
  labs(title = "One-way Sensitivity Analysis - Turkish Community",
       y = "Incremental Net Monetary Benefit (INMB)" ) +
  theme(plot.title = element_text(size = 14),
        axis.title = element_text(size = 8),
        axis.text.x = element_text(angle = 45, hjust = 1)) 


### Tornado plot - Poland
p_p  <- owsa_tornado(valid_owsa_p, min_rel_diff = 0.02, return = "plot", col = "full")+ #Plotting top parameters
  labs(title = "One-way Sensitivity Analysis - Ukrainian Migrant Community",
       y = "ICER(Cost/QALY)" ) +
  theme(plot.title = element_text(size = 14),
        axis.title = element_text(size = 8),
        axis.text.x = element_text(angle = 45, hjust = 1))

### Tornado plot - Slovakia
p_s  <- owsa_tornado(valid_owsa_s, min_rel_diff = 0.02, return = "plot", col = "full")+ #Plotting top parameters
  labs(title = "One-way Sensitivity Analysis - Marginalised Roma Community",
       y = "ICER(Cost/QALY)" ) +
  theme(plot.title = element_text(size = 10),
        axis.title = element_text(size = 8))

### Tornado plot - Greece
p_g  <- owsa_tornado(valid_owsa_g, min_rel_diff = 0.02, return = "plot", col = "full")+ #Plotting top parameters
  labs(title = "One-way Sensitivity Analysis - Migrant Community",
       y = "ICER(Cost/QALY)" ) +
  theme(plot.title = element_text(size = 10),
        axis.title = element_text(size = 8))


# Combined Nehterlands
combined <- (p_m | p_t)  +
  plot_annotation(
    tag_levels = 'a',                      
    theme = theme(plot.tag = element_text(size = 10, face = "bold"))  
  )


# Save images
ggsave("OSWA_M_NL.png", p_m, width = 9, height = 6, dpi =  300) # Moroccan

ggsave("OSWA_T_NL.png", p_t, width = 9, height = 6, dpi =  300) # Turkish

ggsave("OWSA_PL.png", p_p, width = 9, height = 6, dpi =  300)   # Poland

ggsave("OWSA_SL.png", p_s, width = 9, height = 6, dpi =  300)   # Slovakia

ggsave("OWSA_GR.png", p_g, width = 9, height = 6, dpi =  300)   # Greece


##########################################################################
###Running Probabilistic Sensitivity Analysis###
##########################################################################
n_sim    <- 1000   #number of simulations

# Generating parameter set for PSA - Moroccan Community
generate_psa_params_m <- function(n_sim , seed = 071818){
  set.seed(seed) # set a seed to be able to reproduce the same results
  df_psa <- data.frame(
    
    intervention_effect    = rlnorm(n_sim, meanlog = 0.571, sdlog = 0.248),
    
    # Vaccine Efficacy
    vaccine_efficacy       = rbeta(n_sim, shape1 = 183.75, shape2 = 3.75),

    # Reach of intervention
    reach_RIVER            = rbeta(n_sim, shape1 = 29.3, shape2 = 12.56),

    # Baseline vaccine coverage rate
    coverage_baseline      = rbeta(n_sim, shape1 = 79.3, shape2 = 307.5),          
    
    
    # Costs
    cost_RIVER_mat         = rgamma(n_sim, shape = 25, scale = 16), 
    cost_RIVER_hp          = rgamma(n_sim, shape = 25, scale = 8),
    cost_RIVER_train       = rgamma(n_sim, shape = 25, scale = 40),
    cost_RIVER_comen       = rgamma(n_sim, shape = 25, scale = 800),
    cost_total_vaccine     = rgamma(n_sim, shape = 25, scale = 4.8),
    cost_productivity      = rgamma(n_sim, shape = 25, scale = 927.84),
    cost_cerv_1            = rgamma(n_sim, shape = 25, scale = 444.8),
    cost_anal_1            = rgamma(n_sim, shape = 25, scale = 278),
    cost_orop_1            = rgamma(n_sim, shape = 25, scale = 333.6),
    cost_vulv_1            = rgamma(n_sim, shape = 25, scale = 444.8),
    cost_vag_1             = rgamma(n_sim, shape = 25, scale = 444.8),
    cost_pen_1             = rgamma(n_sim, shape = 25, scale = 222.4),
    cost_cerv_dead         = rgamma(n_sim, shape = 25, scale = 1089.76),
    cost_anal_dead_f       = rgamma(n_sim, shape = 25, scale = 1045.2),
    cost_anal_dead_m       = rgamma(n_sim, shape = 25, scale = 1084.2),
    cost_orop_dead_f       = rgamma(n_sim, shape = 25, scale = 1089.76),
    cost_orop_dead_m       = rgamma(n_sim, shape = 25, scale = 1084.2),
    cost_vulv_dead         = rgamma(n_sim, shape = 25, scale = 922.96),
    cost_vag_dead          = rgamma(n_sim, shape = 25, scale = 922.96),
    cost_pen_dead          = rgamma(n_sim, shape = 25, scale = 1084.2),
    cost_follow_cancer     = rgamma(n_sim, shape = 25, scale = 8),
    
    # Vaccine Preventable proportions
    vpr_cervical = rbeta(n_sim, shape1 = 12.13, shape2 = 1.81),
    vpr_anal     = rbeta(n_sim, shape1 = 19.20, shape2 = 4.80),
    vpr_orop_f   = rbeta(n_sim, shape1 = 79.80, shape2 = 319.20),
    vpr_orop_m   = rbeta(n_sim, shape1 = 68.69, shape2 = 152.89),
    vpr_vaginal  = rbeta(n_sim, shape1 = 40.41, shape2 = 28.08),
    vpr_vulval   = rbeta(n_sim, shape1 = 83.84, shape2 = 440.16),
    vpr_penile   = rbeta(n_sim, shape1 = 74.75, shape2 = 224.25),
    
    
    # Disutilities
    disutility_cerv_1      = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_cerv_2      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_cerv_3      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_vulv_1      = rbeta(n_sim, shape1 = 75.76,   shape2 = 239.91),
    disutility_vulv_2      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vulv_3      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vag_1       = rbeta(n_sim, shape1 = 71.72,   shape2 = 184.42),
    disutility_vag_2       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_vag_3       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_1      = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_2      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_anal_3      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_orop_1      = rbeta(n_sim, shape1 = 65.66,   shape2 = 127.46),
    disutility_orop_2      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_orop_3      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_pen_1       = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_pen_2       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_pen_3       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_history_cc  = rbeta(n_sim, shape1 = 91.92,   shape2 = 1057.08),
    disutility_history_oc  = rbeta(n_sim, shape1 = 215.99,  shape2 = 1943.91),
    disutility_history_vac = rbeta(n_sim, shape1 = 150.38,  shape2 = 2356.02)
  )
  return(df_psa)
}

# Generate 1000 PSA samples
psa_samples_m <- generate_psa_params_m(n_sim = n_sim)


#Creating PSA Object
psa_NL_m      <-run_psa(psa_samp = psa_samples_m,
                      params_basecase = parameters_NL_m,
                      FUN = Model_Function,
                      outcomes = c("Cost","Effect", "Inc_Cost", "Inc_Eff","ICER"),
                      currency = "€",
                      progress = TRUE)



#Creating cost and effect matrices
cost_matrix_m <- as.matrix(psa_NL_m$Cost$other_outcome)    
effect_matrix_m <- as.matrix(psa_NL_m$Effect$other_outcome)


#Creating PSA object
bcea_obj_m <- bcea(
  e = effect_matrix_m,
  c = cost_matrix_m,
  ref = 2,                     
  interventions = c("Baseline", "RIVER"),
  Kmax = 100000
)

# Plotting expected incremental benefit plot
nmb_m   <- eib.plot(bcea_obj_m, graph = "ggplot2") +
  geom_line(colour = "blue", linewidth = 1) +
  labs(title = "Expected Incremental Benefit Plot (with 95% CrI) - Moroccan Community")

#Plotting Cost Effectiveness Plane
cep_m  <- ceplane.plot(bcea_obj_m, wtp = wtp_n, graph = "ggplot2")+
  geom_point(color ="blue", size = 1)+
  ylab("Incremental Costs (€)")+
  xlab("Incremental QALYs")+
  labs(title = "Cost Effectiveness Plane - Moroccan Community")


# Extract CEAC data
ceac_df_m <- data.frame(
  k = bcea_obj_m$k,             # WTP thresholds
  p_ce = bcea_obj_m$ceac[, 1]   # probability for the intervention (assuming 2nd option)
)

# Find probability at WTP 
pwtp_m <- ceac_df_m$p_ce[which.min(abs(ceac_df_m$k - wtp_n))]

# Plotting CEAC
ceac_m  <- ceac.plot(bcea_obj_m, graph = "ggplot2") + 
  geom_vline(xintercept = wtp_n, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = wtp_n, y = pwtp_m - 0.1 , 
           label = paste0("At €50k: ", round(pwtp_m * 100, 1), "% cost-effective"), 
           color = "red", hjust = -0.1)+
  labs(title = "Cost Effectiveness Acceptability Curve - Moroccan Community")



#Plotting Expected Value of Information plot
evi.plot(bcea_obj_m, graph = "ggplot2")

############################################################
# PSA - Turkish Community
############################################################
# Generating parameter set for PSA - Turkish Community
generate_psa_params_t <- function(n_sim , seed = 071818){
  set.seed(seed) # set a seed to be able to reproduce the same results
  df_psa <- data.frame(
    
    intervention_effect    = rlnorm(n_sim, meanlog = 0.285, sdlog = 0.279),
    
    # Vaccine Efficacy
    vaccine_efficacy       = rbeta(n_sim, shape1 = 183.75, shape2 = 3.75),
    
    # Reach of intervention
    reach_RIVER            = rbeta(n_sim, shape1 = 29.3, shape2 = 12.56),
    
    # Baseline vaccine coverage rate
    coverage_baseline      = rbeta(n_sim, shape1 = 21.6, shape2 = 109.4),          
    
    
    # Costs
    cost_RIVER_mat         = rgamma(n_sim, shape = 25, scale = 16), 
    cost_RIVER_hp          = rgamma(n_sim, shape = 25, scale = 8),
    cost_RIVER_train       = rgamma(n_sim, shape = 25, scale = 40),
    cost_RIVER_comen       = rgamma(n_sim, shape = 25, scale = 800),
    cost_total_vaccine     = rgamma(n_sim, shape = 25, scale = 4.8),
    cost_productivity      = rgamma(n_sim, shape = 25, scale = 927.84),
    cost_cerv_1            = rgamma(n_sim, shape = 25, scale = 444.8),
    cost_anal_1            = rgamma(n_sim, shape = 25, scale = 278),
    cost_orop_1            = rgamma(n_sim, shape = 25, scale = 333.6),
    cost_vulv_1            = rgamma(n_sim, shape = 25, scale = 444.8),
    cost_vag_1             = rgamma(n_sim, shape = 25, scale = 444.8),
    cost_pen_1             = rgamma(n_sim, shape = 25, scale = 222.4),
    cost_cerv_dead         = rgamma(n_sim, shape = 25, scale = 1089.76),
    cost_anal_dead_f       = rgamma(n_sim, shape = 25, scale = 1045.2),
    cost_anal_dead_m       = rgamma(n_sim, shape = 25, scale = 1084.2),
    cost_orop_dead_f       = rgamma(n_sim, shape = 25, scale = 1089.76),
    cost_orop_dead_m       = rgamma(n_sim, shape = 25, scale = 1084.2),
    cost_vulv_dead         = rgamma(n_sim, shape = 25, scale = 922.96),
    cost_vag_dead          = rgamma(n_sim, shape = 25, scale = 922.96),
    cost_pen_dead          = rgamma(n_sim, shape = 25, scale = 1084.2),
    cost_follow_cancer     = rgamma(n_sim, shape = 25, scale = 8),
    
    # Vaccine Preventable proportions
    vpr_cervical = rbeta(n_sim, shape1 = 12.13, shape2 = 1.81),
    vpr_anal     = rbeta(n_sim, shape1 = 19.20, shape2 = 4.80),
    vpr_orop_f   = rbeta(n_sim, shape1 = 79.80, shape2 = 319.20),
    vpr_orop_m   = rbeta(n_sim, shape1 = 68.69, shape2 = 152.89),
    vpr_vaginal  = rbeta(n_sim, shape1 = 40.41, shape2 = 28.08),
    vpr_vulval   = rbeta(n_sim, shape1 = 83.84, shape2 = 440.16),
    vpr_penile   = rbeta(n_sim, shape1 = 74.75, shape2 = 224.25),
    
    # Disutilities
    disutility_cerv_1      = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_cerv_2      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_cerv_3      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_vulv_1      = rbeta(n_sim, shape1 = 75.76,   shape2 = 239.91),
    disutility_vulv_2      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vulv_3      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vag_1       = rbeta(n_sim, shape1 = 71.72,   shape2 = 184.42),
    disutility_vag_2       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_vag_3       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_1      = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_2      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_anal_3      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_orop_1      = rbeta(n_sim, shape1 = 65.66,   shape2 = 127.46),
    disutility_orop_2      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_orop_3      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_pen_1       = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_pen_2       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_pen_3       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_history_cc  = rbeta(n_sim, shape1 = 91.92,   shape2 = 1057.08),
    disutility_history_oc  = rbeta(n_sim, shape1 = 215.99,  shape2 = 1943.91),
    disutility_history_vac = rbeta(n_sim, shape1 = 150.38,  shape2 = 2356.02)
    
  )
  return(df_psa)
}

# Generate 1000 PSA samples
psa_samples_t <- generate_psa_params_t(n_sim = n_sim)


#Creating PSA Object
psa_NL_t      <-run_psa(psa_samp = psa_samples_t,
                      params_basecase = parameters_NL_t,
                      FUN = Model_Function,
                      outcomes = c("Cost","Effect", "Inc_Cost", "Inc_Eff","ICER"),
                      currency = "€",
                      progress = TRUE)



#Creating cost and effect matrices
cost_matrix_t <- as.matrix(psa_NL_t$Cost$other_outcome)    
effect_matrix_t <- as.matrix(psa_NL_t$Effect$other_outcome)


#Creating PSA object
bcea_obj_t <- bcea(
  e = effect_matrix_t,
  c = cost_matrix_t,
  ref = 2,                     
  interventions = c("Baseline", "RIVER"),
  Kmax = 100000
)

# Plotting expected incremental benefit plot
nmb_t   <- eib.plot(bcea_obj_t, graph = "ggplot2") +
  geom_line(colour = "blue", linewidth = 1) +
  labs(title = "Expected Incremental Benefit Plot (with 95% CrI) - Turkish Community")

#Plotting Cost Effectiveness Plane
cep_t  <- ceplane.plot(bcea_obj_t, wtp = wtp_n, graph = "ggplot2")+
  geom_point(color ="blue", size = 1)+
  ylab("Incremental Costs (€)")+
  xlab("Incremental QALYs") +
  labs(title = "Cost Effectiveness Plane - Turkish Community")


# Extract CEAC data
ceac_df_t <- data.frame(
  k = bcea_obj_t$k,             # WTP thresholds
  p_ce = bcea_obj_t$ceac[, 1]   # probability for the intervention (assuming 2nd option)
)

# Find probability at WTP 
pwtp_t <- ceac_df_t$p_ce[which.min(abs(ceac_df_t$k - wtp_n))]

# Plotting CEAC
ceac_t  <- ceac.plot(bcea_obj_t, graph = "ggplot2") + 
  geom_vline(xintercept = wtp_n, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = wtp_n, y = pwtp_t + 0.05 , 
           label = paste0("At €50k: ", round(pwtp_t * 100, 1), "% cost-effective"), 
           color = "red", hjust = -0.1)+
  labs(title = "Cost Effectiveness Acceptability Curve - Turkish Community")

#Plotting Expected Value of Information plot
evi.plot(bcea_obj_t, graph = "ggplot2")



############################################################
# PSA - Slovakia
############################################################
# Generating parameter set 
generate_psa_params_s <- function(n_sim , seed = 071818){
  set.seed(seed) # set a seed to be able to reproduce the same results
  df_psa <- data.frame(
    
   intervention_effect    = rlnorm(n_sim, meanlog = 0.501, sdlog = 0.109),
    
    # Vaccine Efficacy
    vaccine_efficacy       = rbeta(n_sim, shape1 = 183.75, shape2 = 3.75),
    
    # Reach of intervention
    reach_RIVER            = rbeta(n_sim, shape1 = 29.3, shape2 = 12.56),
    
    # Baseline vaccine coverage rate
   coverage_baseline = rbeta(n_sim, shape1 = 215.99, shape2 = 1943.91),          
    
    
    # Costs
    cost_RIVER_mat         = rgamma(n_sim, shape = 25, scale = 14), 
    cost_RIVER_hp          = rgamma(n_sim, shape = 25, scale = 4),
    cost_RIVER_train       = rgamma(n_sim, shape = 25, scale = 232),
    cost_RIVER_comen       = rgamma(n_sim, shape = 25, scale = 64.9),
    cost_total_vaccine     = rgamma(n_sim, shape = 25, scale = 4.8),
    cost_productivity      = rgamma(n_sim, shape = 25, scale = 216.08),
    cost_cerv_1            = rgamma(n_sim, shape = 25, scale = 298.13),
    cost_anal_1            = rgamma(n_sim, shape = 25, scale = 186.33),
    cost_orop_1            = rgamma(n_sim, shape = 25, scale = 223.59),
    cost_vulv_1            = rgamma(n_sim, shape = 25, scale = 298.13),
    cost_vag_1             = rgamma(n_sim, shape = 25, scale = 298.13),
    cost_pen_1             = rgamma(n_sim, shape = 25, scale = 149.06),
    cost_cerv_dead         = rgamma(n_sim, shape = 25, scale = 730.41),
    cost_anal_dead_f       = rgamma(n_sim, shape = 25, scale = 700.6),
    cost_anal_dead_m       = rgamma(n_sim, shape = 25, scale = 726.68),
    cost_orop_dead_f       = rgamma(n_sim, shape = 25, scale = 730.41),
    cost_orop_dead_m       = rgamma(n_sim, shape = 25, scale = 726.68),
    cost_vulv_dead         = rgamma(n_sim, shape = 25, scale = 618.61),
    cost_vag_dead          = rgamma(n_sim, shape = 25, scale = 618.61),
    cost_pen_dead          = rgamma(n_sim, shape = 25, scale = 726.68),
    cost_follow_cancer     = rgamma(n_sim, shape = 25, scale = 5.36),
    
    # Vaccine Preventable proportions
    vpr_cervical = rbeta(n_sim, shape1 = 12.13, shape2 = 1.81),
    vpr_anal     = rbeta(n_sim, shape1 = 19.20, shape2 = 4.80),
    vpr_orop_f   = rbeta(n_sim, shape1 = 79.80, shape2 = 319.20),
    vpr_orop_m   = rbeta(n_sim, shape1 = 68.69, shape2 = 152.89),
    vpr_vaginal  = rbeta(n_sim, shape1 = 40.41, shape2 = 28.08),
    vpr_vulval   = rbeta(n_sim, shape1 = 83.84, shape2 = 440.16),
    vpr_penile   = rbeta(n_sim, shape1 = 74.75, shape2 = 224.25),
    
    # Disutilities
   disutility_cerv_1      = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
   disutility_cerv_2      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
   disutility_cerv_3      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
   disutility_vulv_1      = rbeta(n_sim, shape1 = 75.76,   shape2 = 239.91),
   disutility_vulv_2      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
   disutility_vulv_3      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
   disutility_vag_1       = rbeta(n_sim, shape1 = 71.72,   shape2 = 184.42),
   disutility_vag_2       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
   disutility_vag_3       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
   disutility_anal_1      = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
   disutility_anal_2      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
   disutility_anal_3      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
   disutility_orop_1      = rbeta(n_sim, shape1 = 65.66,   shape2 = 127.46),
   disutility_orop_2      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
   disutility_orop_3      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
   disutility_pen_1       = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
   disutility_pen_2       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
   disutility_pen_3       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
   disutility_history_cc  = rbeta(n_sim, shape1 = 91.92,   shape2 = 1057.08),
   disutility_history_oc  = rbeta(n_sim, shape1 = 215.99,  shape2 = 1943.91),
   disutility_history_vac = rbeta(n_sim, shape1 = 150.38,  shape2 = 2356.02)
    
  )
  return(df_psa)
}

# Generate 1000 PSA samples
psa_samples_s <- generate_psa_params_s(n_sim = n_sim)


#Creating PSA Object
psa_SL      <-run_psa(psa_samp = psa_samples_s,
                        params_basecase = parameters_SL,
                        FUN = Model_Function,
                        outcomes = c("Cost","Effect", "Inc_Cost", "Inc_Eff","ICER"),
                        currency = "€",
                        progress = TRUE)



#Creating cost and effect matrices
cost_matrix_s <- as.matrix(psa_SL$Cost$other_outcome)    
effect_matrix_s <- as.matrix(psa_SL$Effect$other_outcome)


#Creating PSA object
bcea_obj_s <- bcea(
  e = effect_matrix_s,
  c = cost_matrix_s,
  ref = 2,                     
  interventions = c("Baseline", "RIVER"),
  Kmax = 100000
)

# Plotting expected incremental benefit plot
nmb_s   <- eib.plot(bcea_obj_s, graph = "ggplot2") +
  geom_line(colour = "blue", linewidth = 1) +
  labs(title = "Expected Incremental Benefit Plot (with 95% CrI) - Marginalised Roma Community")

#Plotting Cost Effectiveness Plane
cep_s  <- ceplane.plot(bcea_obj_s, wtp = wtp_s, graph = "ggplot2")+
  geom_point(color ="blue", size = 1)+
  ylab("Incremental Costs (€)")+
  xlab("Incremental QALYs") +
  labs(title = "Cost Effectiveness Plane - Marginalised Roma Community")


# COST EFFECTIVENESS ACCEPTABILITY CURVE
# Extract CEAC data
ceac_df_s <- data.frame(
  k = bcea_obj_s$k,             # WTP thresholds
  p_ce = bcea_obj_s$ceac[, 1]   # probability for the intervention (assuming 2nd option)
)

# Find probability at WTP 
gdp_s  <- 24145
pwtp_s <- ceac_df_s$p_ce[which.min(abs(ceac_df_s$k - wtp_s))]
pwtp_s2 <- ceac_df_s$p_ce[which.min(abs(ceac_df_s$k - gdp_s))]

# Plotting CEAC
ceac_s  <- ceac.plot(bcea_obj_s, graph = "ggplot2") + 
  geom_vline(xintercept = gdp_s, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = gdp_s, y = pwtp_s2 + 0.15 , 
           label = paste0("At 1XGDP: ", round(pwtp_s2 * 100, 1), "% cost-effective"), 
           color = "red", hjust = 0.5) +
  geom_vline(xintercept = wtp_s, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = wtp_s, y = pwtp_s - 0.15 , 
           label = paste0("At 3XGDP: ", round(pwtp_s * 100, 1), "% cost-effective"), 
           color = "red", hjust = 0.5) +
  labs(title = "Cost Effectiveness Acceptability Curve - Marginalised Roma Community")

#Plotting Expected Value of Information plot
evi.plot(bcea_obj_s, graph = "ggplot2")



############################################################
# PSA - Poland
############################################################
# Generating parameter set 
generate_psa_params_p <- function(n_sim , seed = 071818){
  set.seed(seed) # set a seed to be able to reproduce the same results
  df_psa <- data.frame(
    
    # Intervention effect (Relative Risk)
    intervention_effect = rlnorm(n_sim, meanlog = 0.1366, sdlog = 0.0951), # log(94/82), SE from counts
    # Vaccine Efficacy
    vaccine_efficacy       = rbeta(n_sim, shape1 = 183.75, shape2 = 3.75),
    
    # Reach of intervention
    reach_RIVER            = rbeta(n_sim, shape1 = 29.3, shape2 = 12.56),
    
    # Baseline vaccine coverage rate
    coverage_baseline      = rbeta(n_sim, shape1 = 215.99, shape2 = 1943.91), # 10% assumption, as SK and GR          
    
    
    # Costs
    cost_RIVER_mat         = rgamma(n_sim, shape = 25, scale = 8), 
    cost_RIVER_hp          = rgamma(n_sim, shape = 25, scale = 8),
    cost_RIVER_train       = rgamma(n_sim, shape = 25, scale = 40),
    cost_RIVER_comen       = rgamma(n_sim, shape = 25, scale = 64.8),
    cost_total_vaccine     = rgamma(n_sim, shape = 25, scale = 6.36),
    cost_productivity      = rgamma(n_sim, shape = 25, scale = 118.48),
    cost_cerv_1            = rgamma(n_sim, shape = 25, scale = 258.06),
    cost_anal_1            = rgamma(n_sim, shape = 25, scale = 161.29),
    cost_orop_1            = rgamma(n_sim, shape = 25, scale = 193.54),
    cost_vulv_1            = rgamma(n_sim, shape = 25, scale = 258.06),
    cost_vag_1             = rgamma(n_sim, shape = 25, scale = 258.06),
    cost_pen_1             = rgamma(n_sim, shape = 25, scale = 129.03),
    cost_cerv_dead         = rgamma(n_sim, shape = 25, scale = 632.24),
    cost_anal_dead_f       = rgamma(n_sim, shape = 25, scale = 606.44),
    cost_anal_dead_m       = rgamma(n_sim, shape = 25, scale = 629.02),
    cost_orop_dead_f       = rgamma(n_sim, shape = 25, scale = 632.24),
    cost_orop_dead_m       = rgamma(n_sim, shape = 25, scale = 629.02),
    cost_vulv_dead         = rgamma(n_sim, shape = 25, scale = 535.67),
    cost_vag_dead          = rgamma(n_sim, shape = 25, scale = 535.67),
    cost_pen_dead          = rgamma(n_sim, shape = 25, scale = 629.02),
    cost_follow_cancer     = rgamma(n_sim, shape = 25, scale = 4.64),
    
    # Vaccine Preventable proportions
    vpr_cervical = rbeta(n_sim, shape1 = 12.13, shape2 = 1.81),
    vpr_anal     = rbeta(n_sim, shape1 = 19.20, shape2 = 4.80),
    vpr_orop_f   = rbeta(n_sim, shape1 = 79.80, shape2 = 319.20),
    vpr_orop_m   = rbeta(n_sim, shape1 = 68.69, shape2 = 152.89),
    vpr_vaginal  = rbeta(n_sim, shape1 = 40.41, shape2 = 28.08),
    vpr_vulval   = rbeta(n_sim, shape1 = 83.84, shape2 = 440.16),
    vpr_penile   = rbeta(n_sim, shape1 = 74.75, shape2 = 224.25),
    
    # Disutilities
    disutility_cerv_1      = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_cerv_2      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_cerv_3      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_vulv_1      = rbeta(n_sim, shape1 = 75.76,   shape2 = 239.91),
    disutility_vulv_2      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vulv_3      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vag_1       = rbeta(n_sim, shape1 = 71.72,   shape2 = 184.42),
    disutility_vag_2       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_vag_3       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_1      = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_2      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_anal_3      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_orop_1      = rbeta(n_sim, shape1 = 65.66,   shape2 = 127.46),
    disutility_orop_2      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_orop_3      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_pen_1       = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_pen_2       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_pen_3       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_history_cc  = rbeta(n_sim, shape1 = 91.92,   shape2 = 1057.08),
    disutility_history_oc  = rbeta(n_sim, shape1 = 215.99,  shape2 = 1943.91),
    disutility_history_vac = rbeta(n_sim, shape1 = 150.38,  shape2 = 2356.02)
    
  )
  return(df_psa)
}

# Generate 1000 PSA samples
psa_samples_p <- generate_psa_params_p(n_sim = n_sim)


#Creating PSA Object
psa_PL      <-run_psa(psa_samp = psa_samples_p,
                        params_basecase = parameters_PL,
                        FUN = Model_Function,
                        outcomes = c("Cost","Effect", "Inc_Cost", "Inc_Eff","ICER"),
                        currency = "€",
                        progress = TRUE)



#Creating cost and effect matrices
cost_matrix_p <- as.matrix(psa_PL$Cost$other_outcome)    
effect_matrix_p <- as.matrix(psa_PL$Effect$other_outcome)


#Creating PSA object
bcea_obj_p <- bcea(
  e = effect_matrix_p,
  c = cost_matrix_p,
  ref = 2,
  interventions = c("Baseline", "RIVER"),
  k = seq(0, 200000, by = 200)
)


#Plotting Cost Effectiveness Plane
cep_p   <- ceplane.plot(bcea_obj_p, wtp = wtp_p, graph = "ggplot2")+
  geom_point(color ="blue", size = 1)+
  ylab("Incremental Costs (€)")+
  xlab("Incremental QALYs") +
  labs(title = "Cost Effectiveness Plane - Ukrainian Migrant Community")

# Plotting expected incremental benefit plot
nmb_p   <- eib.plot(bcea_obj_p, graph = "ggplot2") +
  geom_line(colour = "blue", linewidth = 1) +
  labs(title = "Expected Incremental Benefit Plot (with 95% CrI) - Ukrainian Migrants Community")

#Plotting Cost Effectiveness Acceptability Curve
# Extract CEAC data
ceac_df_p <- data.frame(
  k = bcea_obj_p$k,             # WTP thresholds
  p_ce = bcea_obj_p$ceac[, 1]   # probability for the intervention (assuming 2nd option)
)

# Find probability at WTP
gdp_p  <- 23094
pwtp_p <- ceac_df_p$p_ce[which.min(abs(ceac_df_p$k - wtp_p))]
pwtp_p2 <- ceac_df_p$p_ce[which.min(abs(ceac_df_p$k - gdp_p))]

# Plotting CEAC
ceac_p   <- ceac.plot(bcea_obj_p, graph = "ggplot2") + 
  geom_vline(xintercept = gdp_p, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = gdp_p, y = pwtp_p2 + 0.25 , 
           label = paste0("At 1XGDP: ", round(pwtp_p2 * 100, 1), "% cost-effective"), 
           color = "red", hjust = 0.5) +
  geom_vline(xintercept = wtp_p, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = wtp_p, y = pwtp_p + 0.15 , 
           label = paste0("At 3XGDP: ", round(pwtp_p * 100, 1), "% cost-effective"), 
           color = "red", hjust = 0.5) +
    labs(title = "Cost Effectiveness Acceptability Curve - Ukrainian Migrants Community")

#Plotting Expected Value of Information plot
evi.plot(bcea_obj_p, graph = "ggplot2")






############################################################
# PSA - Greece
############################################################
# Generating parameter set 
generate_psa_params_g <- function(n_sim , seed = 071818){
  set.seed(seed) # set a seed to be able to reproduce the same results
  df_psa <- data.frame(
    
    intervention_effect    = rlnorm(n_sim, meanlog = 0.531, sdlog = 0.093),
    
    # Vaccine Efficacy
    vaccine_efficacy       = rbeta(n_sim, shape1 = 183.75, shape2 = 3.75),
    
    # Reach of intervention
    reach_RIVER            = rbeta(n_sim, shape1 = 29.3, shape2 = 12.56),
    
    # Baseline vaccine coverage rate
    coverage_baseline = rbeta(n_sim, shape1 = 215.99, shape2 = 1943.91),          
    
    
    # Costs
    cost_RIVER_mat         = rgamma(n_sim, shape = 25, scale = 2.4), 
    cost_RIVER_hp          = rgamma(n_sim, shape = 25, scale = 3.2),
    cost_RIVER_train       = rgamma(n_sim, shape = 25, scale = 309.6),
    cost_RIVER_comen       = rgamma(n_sim, shape = 25, scale = 11.2),
    cost_total_vaccine     = rgamma(n_sim, shape = 25, scale = 4.8),
    cost_productivity      = rgamma(n_sim, shape = 25, scale = 221.6),
    cost_cerv_1            = rgamma(n_sim, shape = 25, scale = 306.912),
    cost_anal_1            = rgamma(n_sim, shape = 25, scale = 191.82),
    cost_orop_1            = rgamma(n_sim, shape = 25, scale = 230.184),
    cost_vulv_1            = rgamma(n_sim, shape = 25, scale = 306.912),
    cost_vag_1             = rgamma(n_sim, shape = 25, scale = 306.912),
    cost_pen_1             = rgamma(n_sim, shape = 25, scale = 153.456),
    cost_cerv_dead         = rgamma(n_sim, shape = 25, scale = 751.936),
    cost_anal_dead_f       = rgamma(n_sim, shape = 25, scale = 721.244),
    cost_anal_dead_m       = rgamma(n_sim, shape = 25, scale = 748.1),
    cost_orop_dead_f       = rgamma(n_sim, shape = 25, scale = 751.936),
    cost_orop_dead_m       = rgamma(n_sim, shape = 25, scale = 748.1),
    cost_vulv_dead         = rgamma(n_sim, shape = 25, scale = 636.844),
    cost_vag_dead          = rgamma(n_sim, shape = 25, scale = 636.844),
    cost_pen_dead          = rgamma(n_sim, shape = 25, scale = 748.1),
    cost_follow_cancer     = rgamma(n_sim, shape = 25, scale = 5.52),
    
    # Vaccine Preventable proportions
    vpr_cervical = rbeta(n_sim, shape1 = 12.13, shape2 = 1.81),
    vpr_anal     = rbeta(n_sim, shape1 = 19.20, shape2 = 4.80),
    vpr_orop_f   = rbeta(n_sim, shape1 = 79.80, shape2 = 319.20),
    vpr_orop_m   = rbeta(n_sim, shape1 = 68.69, shape2 = 152.89),
    vpr_vaginal  = rbeta(n_sim, shape1 = 40.41, shape2 = 28.08),
    vpr_vulval   = rbeta(n_sim, shape1 = 83.84, shape2 = 440.16),
    vpr_penile   = rbeta(n_sim, shape1 = 74.75, shape2 = 224.25),
    
    # Disutilities
    disutility_cerv_1      = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_cerv_2      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_cerv_3      = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_vulv_1      = rbeta(n_sim, shape1 = 75.76,   shape2 = 239.91),
    disutility_vulv_2      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vulv_3      = rbeta(n_sim, shape1 = 79.80,   shape2 = 319.20),
    disutility_vag_1       = rbeta(n_sim, shape1 = 71.72,   shape2 = 184.42),
    disutility_vag_2       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_vag_3       = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_1      = rbeta(n_sim, shape1 = 74.75,   shape2 = 224.25),
    disutility_anal_2      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_anal_3      = rbeta(n_sim, shape1 = 78.79,   shape2 = 296.40),
    disutility_orop_1      = rbeta(n_sim, shape1 = 65.66,   shape2 = 127.46),
    disutility_orop_2      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_orop_3      = rbeta(n_sim, shape1 = 66.67,   shape2 = 135.36),
    disutility_pen_1       = rbeta(n_sim, shape1 = 70.71,   shape2 = 173.12),
    disutility_pen_2       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_pen_3       = rbeta(n_sim, shape1 = 73.74,   shape2 = 209.88),
    disutility_history_cc  = rbeta(n_sim, shape1 = 91.92,   shape2 = 1057.08),
    disutility_history_oc  = rbeta(n_sim, shape1 = 215.99,  shape2 = 1943.91),
    disutility_history_vac = rbeta(n_sim, shape1 = 150.38,  shape2 = 2356.02)
    
  )
  return(df_psa)
}

# Generate 1000 PSA samples
psa_samples_g <- generate_psa_params_g(n_sim = n_sim)


#Creating PSA Object
psa_GR      <-run_psa(psa_samp = psa_samples_g,
                      params_basecase = parameters_GR,
                      FUN = Model_Function,
                      outcomes = c("Cost","Effect", "Inc_Cost", "Inc_Eff","ICER"),
                      currency = "€",
                      progress = TRUE)



#Creating cost and effect matrices
cost_matrix_g <- as.matrix(psa_GR$Cost$other_outcome)    
effect_matrix_g <- as.matrix(psa_GR$Effect$other_outcome)


#Creating PSA object
bcea_obj_g <- bcea(
  e = effect_matrix_g,
  c = cost_matrix_g,
  ref = 2,                     
  interventions = c("Baseline", "RIVER"),
  Kmax = 100000
)

# Plotting expected incremental benefit plot
nmb_g   <- eib.plot(bcea_obj_g, graph = "ggplot2") +
  geom_line(colour = "blue", linewidth = 1) +
  labs(title = "Expected Incremental Benefit Plot (with 95% CrI) - Migrant Community (Greece)")
  
#Plotting Cost Effectiveness Plane
cep_g   <- ceplane.plot(bcea_obj_g, wtp = wtp_g, graph = "ggplot2")+
  geom_point(color ="blue", size = 1)+
  ylab("Incremental Costs (€)")+
  xlab("Incremental QALYs") +
  labs(title = "Cost Effectiveness Acceptability Curve - Migrant Community (Greece)")



# COST EFFECTIVENESS ACCEPTABILITY CURVE
# Extract CEAC data
ceac_df_g <- data.frame(
  k = bcea_obj_g$k,             # WTP thresholds
  p_ce = bcea_obj_g$ceac[, 1]   # probability for the intervention (assuming 2nd option)
)

# Find probability at WTP 
gdp_g  <- 22841
pwtp_g <- ceac_df_g$p_ce[which.min(abs(ceac_df_g$k - wtp_g))]
pwtp_g2 <- ceac_df_g$p_ce[which.min(abs(ceac_df_g$k - gdp_g))]

# Plotting CEAC
ceac_g   <- ceac.plot(bcea_obj_g, graph = "ggplot2") + 
  geom_vline(xintercept = gdp_g, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = gdp_g, y = pwtp_g2 + 0.25 , 
           label = paste0("At 1XGDP: ", round(pwtp_g2 * 100, 1), "% cost-effective"), 
           color = "red", hjust = 0.5) +
  geom_vline(xintercept = wtp_g, linetype = "dashed", color = "blue", size = 1) +
  annotate("text", x = wtp_g, y = pwtp_g - 0.25 , 
           label = paste0("At 3XGDP: ", round(pwtp_g * 100, 1), "% cost-effective"), 
           color = "red", hjust = 0.5)+
  labs(title = "Cost Effectiveness Acceptability Curve - Migrant Community (Greece)")


#Plotting Expected Value of Information plot
evi.plot(bcea_obj_g, graph = "ggplot2")

#------------------------------------------------------
# Combining  PSA plots
#------------------------------------------------------
combined_NL <- (cep_m | ceac_m) / (cep_t | ceac_t) +
  plot_annotation(
    tag_levels = 'a',                      
    theme = theme(plot.tag = element_text(size = 10, face = "bold"))  
  )
# Save a single image
ggsave("PSA_NL.png", combined_NL, width = 16, height = 12, dpi =  300)


combined_SL <- (cep_s | ceac_s) +
  plot_annotation(
    tag_levels = 'a',                      
    theme = theme(plot.tag = element_text(size = 10, face = "bold"))  
  )
# Save a single image
ggsave("PSA_SL.png", combined_SL, width = 16, height = 6, dpi =  300)


combined_PL <-  (cep_p | ceac_p) +
  plot_annotation(
    tag_levels = 'a',                      
    theme = theme(plot.tag = element_text(size = 10, face = "bold"))  
  )
# Save a single image
ggsave("PSA_PL.png", combined_PL, width = 16, height = 6, dpi =  300)


combined_GR <-  (cep_g | ceac_g) +
  plot_annotation(
    tag_levels = 'a',                      
    theme = theme(plot.tag = element_text(size = 10, face = "bold"))  
  )
# Save a single image
ggsave("PSA_GR.png", combined_GR, width = 16, height = 6, dpi =  300)

#----------------------------------------------------------------
# Expected Incremental Benefit Plots
#----------------------------------------------------------------
# Making margins consistent across plots
nmb_s <- nmb_s + theme(plot.margin = margin(15, 10, 10, 10))
nmb_g <- nmb_g + theme(plot.margin = margin(15, 10, 10, 10))
nmb_p <- nmb_p + theme(plot.margin = margin(15, 10, 10, 10))


layout_design   <- "
A#
B#
C#
"

combined_EIB <- nmb_s + nmb_g + nmb_p +
  plot_layout(
    design = layout_design,
    widths = c(1, 1)
  ) +
  plot_annotation(
    tag_levels = "a",
    theme = theme(
      plot.tag = element_text(size = 10, face = "bold"),
      plot.margin = margin(10, 10, 10, 10)
    )
  )
# Save a single image
ggsave("EIB.png", combined_EIB, width = 10, height = 15, dpi =  300)
