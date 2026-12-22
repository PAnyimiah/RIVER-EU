
### General Setup
cycle_length <- 1   # cycle length equal to one year 
n_age_init_g   <- 9  # age at baseline
n_age_max    <- 100 # maximum age of follow up
n_cycles_g     <- (n_age_max - n_age_init_g)/cycle_length # time horizon, number of cycles
v_names_cycles_g <- paste("",0:(n_cycles_g - 1))

### Strategies 
v_names_str     <- c("Baseline",         # store the strategy names
                     "RIVER-EU")

n_str           <- length(v_names_str)           # number of strategies

### Discount weight for costs and effects  (WHO guide for standardised eco. eval.)
d_c_g    <- 0.03   # discount weight for costs
d_e_g    <- 0.03    # discount weight for effects

#Cost effectiveness threshold
wtp_g   <- 68523  # 3-times GDP

#Population
N_total_g     <- 2400         #Total population size

pop_f_g       <- 0.5*N_total_g  # Female population
pop_m_g       <- 0.5*N_total_g  # Male population

#Vaccine data
vac_cov_baseline_g <- 0.1        # baseline vaccine coverage 
RIVER_effect_g     <- 1.7        # effect of RIVER-EU intervention 
vac_eff_cc       <- 0.98         # vaccine efficacy REF: Qendri et al 0.98 (95% CI 0.95 - 0.99)

#Vaccine preventable proportion   (Ref: https://www.rivm.nl/sites/default/files/2020-01/Projected%20direct%20benefit%20of%20vaccination%20against%20HPV.pdf)
vpr_cervical  <- 0.87
vpr_anal      <- 0.8
vpr_orop_f    <- 0.2
vpr_orop_m    <- 0.31
vpr_vaginal   <- 0.59
vpr_vulval    <- 0.16
vpr_penile    <- 0.25

#Age-Dependent Background Mortality rates - female
mort_age_g <- read_excel("Greece.xlsx", sheet = "Mortality")
v_r_mort_by_age_f_g <- mort_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(Female) %>%
  as.matrix()

## Age-specific transition rates to the Dead state from all non-cancer states
v_r_HDage_f_g  <- rep(v_r_mort_by_age_f_g, each = 1/cycle_length)

#Naming age-specific mortality vector
names(v_r_HDage_f_g) <- v_names_cycles_g

#Age-Dependent Background Mortality rates - Male
v_r_mort_by_age_m_g <- mort_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(Male) %>%
  as.matrix()

## Age-specific transition rates to the Dead state from all non-cancer states
v_r_HDage_m_g  <- rep(v_r_mort_by_age_m_g, each = 1/cycle_length)

#Naming age-specific mortality vector
names(v_r_HDage_m_g) <- v_names_cycles_g

#Age-dependent Incident rates - Cervical Cancer
cerv_in_age_g <- read_excel("Greece.xlsx", sheet = "Cervical")
v_r_inci_by_age_cc_g <-  cerv_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Annual IR`) %>%
  as.matrix()

## Age-specific transition rates to the Cervical Cancer state from Healthy 
v_r_HCCage_g  <- rep(v_r_inci_by_age_cc_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HCCage_g) <- v_names_cycles_g


#Age-dependent Incident rates - Anal Cancer(Female)
an_in_age_g <- read_excel("Greece.xlsx", sheet = "Anal")
v_r_inci_by_age_acf_g <-  an_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Female`) %>%
  as.matrix()

## Age-specific transition rates to the Anal Cancer state from Healthy 
v_r_HACage_f_g  <- rep(v_r_inci_by_age_acf_g , each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HACage_f_g) <- v_names_cycles_g


#Age-dependent Incident rates - Anal Cancer(Male)
v_r_inci_by_age_acm_g <-  an_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Male`) %>%
  as.matrix()

## Age-specific transition rates to the Anal Cancer state from Healthy 
v_r_HACage_m_g  <- rep(v_r_inci_by_age_acm_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HACage_m_g) <- v_names_cycles_g


#Age-dependent Incident rates - Oropharyngeal Cancer(Female)
oro_in_age_g <- read_excel("Greece.xlsx", sheet = "Oropharyngeal")
v_r_inci_by_age_ocf_g <-  oro_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Female`) %>%
  as.matrix()

## Age-specific transition rates to the Oropharyngeal Cancer state from Healthy
v_r_HOCage_f_g  <- rep(v_r_inci_by_age_ocf_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HOCage_f_g) <- v_names_cycles_g


#Age-dependent Incident rates - Oropharyngeal Cancer(Male)
v_r_inci_by_age_ocm_g <-  oro_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Male`) %>%
  as.matrix()

## Age-specific transition rates to the Oropharyngeal Cancer state from Healthy 
v_r_HOCage_m_g  <- rep(v_r_inci_by_age_ocm_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HOCage_m_g) <- v_names_cycles_g


#Age-dependent Incident rates - Penile Cancer
pen_in_age_g <- read_excel("Greece.xlsx", sheet = "Penile")
v_r_inci_by_age_pc_g <-  pen_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Annual IR`) %>%
  as.matrix()

## Age-specific transition rates to the Penile Cancer state from Healthy 
v_r_HPCage_g  <- rep(v_r_inci_by_age_pc_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HPCage_g) <- v_names_cycles_g

#Age-dependent Incident rates - Vaginal Cancer
vag_in_age_g <- read_excel("Greece.xlsx", sheet = "Vaginal")
v_r_inci_by_age_vac_g <-  vag_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Annual IR`) %>%
  as.matrix()

## Age-specific transition rates to the Vaginal Cancer state from Healthy 
v_r_HVaCage_g  <- rep(v_r_inci_by_age_vac_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HVaCage_g) <- v_names_cycles_g

#Age-dependent Incident rates - Vulval Cancer
vul_in_age_g <- read_excel("Greece.xlsx", sheet = "Vulva")
v_r_inci_by_age_vc_g <-  vul_in_age_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Annual IR`) %>%
  as.matrix()

## Age-specific transition rates to the Vulval Cancer state from Healthy 
v_r_HVCage_g  <- rep(v_r_inci_by_age_vc_g, each = 1/cycle_length)

#Naming age-specific incidence vector
names(v_r_HVCage_g) <- v_names_cycles_g

##Cancer Mortality
#10-year  cervical cancer mortality 
v_r_CCmort <- c(0.13,0.09,0.06,0.04,0.04,0.03,0.02,0.02,0.02,0.02) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_CCmort) <- v_Cancer_tunnel_CC

#10-year anal cancer mortality - female
v_r_ACmort_f <- c(0.14,0.12,0.07,0.05,0.05,0.05,0.03,0.04,0.04,0.05) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_ACmort_f) <- v_Cancer_tunnel_AC

#10-year anal cancer mortality - male
v_r_ACmort_m <- c(0.16,0.16,0.09,0.08,0.06,0.05,0.06,0.06,0.04,0.04) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_ACmort_m) <- v_Cancer_tunnel_AC

#10-year oropharyngeal cancer mortality - female
v_r_OCmort_f <- c(0.17,0.12,0.08,0.07,0.07,0.07,0.07,0.06,0.07,0.07) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_OCmort_f) <- v_Cancer_tunnel_OC

#10-year oropharyngeal cancer mortality - male
v_r_OCmort_m <- c(0.19,0.15,0.1,0.09,0.07,0.08,0.08,0.07,0.07,0.08) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_OCmort_m) <- v_Cancer_tunnel_OC

#10-year  penile cancer mortality 
v_r_PCmort <- c(0.14,0.13,0.07,0.05,0.06,0.06,0.05,0.06,0.06,0.06) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_PCmort) <- v_Cancer_tunnel_PC

#10-year  Vaginal cancer mortality 
v_r_VaCmort <- c(0.28,0.21,0.15,0.10,0.08,0.10,0.04,0.05,0.03,0.02) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_VaCmort) <- v_Cancer_tunnel_VaC

#10-year  Vulval cancer mortality 
v_r_VCmort <- c(0.28,0.21,0.15,0.10,0.08,0.10,0.04,0.05,0.03,0.02) #Ref: https://nkr-cijfers.iknl.nl/viewer/
names(v_r_VCmort) <- v_Cancer_tunnel_VC



##Transforming rates to probabilities adjusting by cycle length##
#Probability of moving from any non-cancer state to death
v_p_HD_f_g <- rate_to_prob(v_r_HDage_f_g, t = cycle_length)  #age-specific general mortality risk - female
v_p_HD_m_g <- rate_to_prob(v_r_HDage_m_g, t = cycle_length)  #age-specific general mortality risk - male

#Probability of moving from healthy to cancer without vaccination
v_p_HCC_g <- rate_to_prob(v_r_HCCage_g, t = cycle_length)        #age-specific cervical cancer incidence risk
v_p_HAC_f_g <- rate_to_prob(v_r_HACage_f_g, t = cycle_length)    #age-specific anal cancer incidence risk - female
v_p_HAC_m_g <- rate_to_prob(v_r_HACage_m_g, t = cycle_length)    #age-specific anal cancer incidence risk - male
v_p_HOC_f_g <- rate_to_prob(v_r_HOCage_f_g, t = cycle_length)    #age-specific oropharyngeal cancer incidence risk - female
v_p_HOC_m_g <- rate_to_prob(v_r_HOCage_m_g, t = cycle_length)    #age-specific oropharyngeal cancer incidence risk - male
v_p_HPC_g <- rate_to_prob(v_r_HPCage_g, t = cycle_length)        #age-specific Penile cancer incidence risk
v_p_HVaC_g <- rate_to_prob(v_r_HVaCage_g, t = cycle_length)      #age-specific vaginal cancer incidence risk
v_p_HVC_g <- rate_to_prob(v_r_HVCage_g, t = cycle_length)        #age-specific vulval cancer incidence risk


#Probability of moving from cancer states to death
v_p_CC_D   <-rate_to_prob(v_r_CCmort, t = cycle_length)    #cervical cancer mortality risk from year of diagnosis
v_p_AC_D_f <-rate_to_prob(v_r_ACmort_f, t = cycle_length)  #anal cancer mortality risk from year of diagnosis - female
v_p_AC_D_m <-rate_to_prob(v_r_ACmort_m, t = cycle_length)  #anal cancer mortality risk from year of diagnosis - male
v_p_OC_D_f <-rate_to_prob(v_r_OCmort_f, t = cycle_length)  #oropharyngeal cancer mortality risk from year of diagnosis - female
v_p_OC_D_m <-rate_to_prob(v_r_OCmort_m, t = cycle_length)  #oropharyngeal cancer mortality risk from year of diagnosis - male
v_p_PC_D   <-rate_to_prob(v_r_PCmort, t = cycle_length)    #penile cancer mortality risk from year of diagnosis
v_p_VaC_D  <-rate_to_prob(v_r_VaCmort, t = cycle_length)   #vaginal cancer mortality risk from year of diagnosis
v_p_VC_D   <-rate_to_prob(v_r_VCmort, t = cycle_length)    #vulval cancer mortality risk from year of diagnosis

#######################################################################
##Productivity Losses
#######################################################################

#Annual Productivity Losses(calculated using friction costs method)
c_prod_g   <- 5540 # 100% productivity loss (Calculated using friction period of 60.6days and hourly wage of 16euros)

#######################################################################
##Costs
#######################################################################
p_vaccine_g    <- 120     # Total vaccination cost of 2-dose schedule (Sollie et al 2025)

# Cost of Intervention (From RIVER-EU implementation)
c_RIVER_train_g<- 7740    # fixed training & capacity building costs
c_RIVER_comen_g<- 280   # cost of community of engagement
r_RIVER      <- 0.7     # reach of intervention (Assumption, use percentage of population using public health services)
c_RIVER_hp_g   <- 80     # session costs for health promotors (2)
c_RIVER_mat_g  <- 60     # cost of materials per session
n_RIVER_sess <- 20      # number of people per session


#Cost of treatment of cancers (Derived from Dutch costs using price level indices)
c_CC_1_g       <- 7672.8   # Cost of treatment of cervical cancer in first year 
c_AC_1_g       <- 4795.5      # Cost of treatment of anal cancer in first year
c_OC_1_g       <- 5754.6      # Cost of treatment of oropharyngeal cancer in first year 
c_VC_1_g       <- 7672.8   # Cost of treatment of vulval cancer in first year
c_VaC_1_g      <- 7672.8   # Cost of treatment of vaginal cancer in first year
c_PC_1_g       <- 3836.4      # Cost of treatment of penile cancer in first year

#Cost of Palliative care of cancers (Derived from Dutch costs using price level indices)
c_CC_d_g       <- 18798.4   # Cost of palliative care for cervical cancer  
c_AC_d_f_g     <- 18031.1    # Cost of palliative care for anal cancer - females
c_AC_d_m_g     <- 18702.5    # Cost of palliative care for anal cancer - males
c_OC_d_f_g     <- 18798.4    # Cost of palliative care for oropharyngeal cancer - females 
c_OC_d_m_g     <- 18702.5    # Cost of palliative care for oropharyngeal cancer - males
c_VC_d_g       <- 15921.1   # Cost of palliative care for vulval cancer
c_VaC_d_g      <- 15921.1   # Cost of palliative care for vaginal cancer
c_PC_d_g       <- 18702.5    # Cost of palliative care for penile cancer

#Cost of follow-up post HPV-related cancer
c_follow_up  <- 138





## Utilities
#Age-specific utilities: Females - Healthy (correct it !!!!!)
utility_f_g <- read_excel("Greece.xlsx", sheet = "QoL")
v_u_fem_by_age_g <-  utility_f_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Female`) %>%
  as.matrix()

# Vector of Age-specific Utilities:Females - Healthy
v_u_FH_g  <- rep(v_u_fem_by_age_g, each = 1/cycle_length)

#Age-specific utilities: Males - Healthy   (correct it!!!!!)
utility_m_g <- read_excel("Greece.xlsx", sheet = "QoL")
v_u_male_by_age_g <-  utility_m_g %>% 
  dplyr::filter(Age >= n_age_init_g & Age < n_age_max) %>%
  dplyr::select(`Male`) %>%
  as.matrix()

# Vector of Age-specific Utilities:Males - Healthy
v_u_MH_g  <- rep(v_u_male_by_age_g, each = 1/cycle_length)

# Disutilities during cervical cancer 
du_CC1  <- 0.29 #Disutility 1st year with cervical cancer
du_CC2  <- 0.26 #Disutility 2nd year with cervical cancer
du_CC3  <- 0.26 #Disutility 3rd year with cervical cancer

# Disutilities during anal cancer 
du_AC1  <- 0.25 #Disutility 1st year with anal cancer
du_AC2  <- 0.21 #Disutility 2nd year with anal cancer
du_AC3  <- 0.21 #Disutility 3rd year with anal cancer

# Disutilities during vulval cancer 
du_VC1  <- 0.24 #Disutility 1st year with vulval cancer
du_VC2  <- 0.20 #Disutility 2nd year with vulval cancer
du_VC3  <- 0.20 #Disutility 3rd year with vulval cancer

# Disutilities during vaginal cancer 
du_VaC1  <- 0.28 #Disutility 1st year with vaginal cancer
du_VaC2  <- 0.25 #Disutility 2nd year with vaginal cancer
du_VaC3  <- 0.25 #Disutility 3rd year with vaginal cancer

# Disutilities during oropharyngeal cancer 
du_OC1  <- 0.34 #Disutility 1st year with oropharyngeal cancer
du_OC2  <- 0.33 #Disutility 2nd year with oropharyngeal cancer
du_OC3  <- 0.33 #Disutility 3rd year with oropharyngeal cancer

# Disutilities during penile cancer 
du_PC1  <- 0.29 #Disutility 1st year with penile cancer
du_PC2  <- 0.26 #Disutility 2nd year with penile cancer
du_PC3  <- 0.26 #Disutility 3rd year with penile cancer

# Residual cancer Disutility 
du_HC_cc    <- 0.08    # Residual Disutility for cervical/penile/vulvar and anal cancers
du_HC_oc    <- 0.10    # Residual Disutility for orpharyngeal cancer
du_HC_vac   <- 0.06    # Residual disutility for vaginal cancer

u_Dead   <- 0    #utility for dead state




##### Making a list of all parameters #####
parameters_GR <- list(initial_age = n_age_init_g,
                      numb_cycles = n_cycles_g,              #List of parameters for Moroccan community
                      population = N_total_g,
                      cycle_length = cycle_length,
                      discount_effects = d_e_g,
                      discount_costs = d_c_g,
                      CE_threshold = wtp_g,
                      population_male = pop_m_g,
                      population_female = pop_f_g,
                      coverage_baseline = vac_cov_baseline_g,
                      intervention_effect = RIVER_effect_g,
                      vaccine_efficacy = vac_eff_cc,
                      vpr_cervical = vpr_cervical,
                      vpr_anal = vpr_anal,
                      vpr_orop_f = vpr_orop_f,
                      vpr_orop_m = vpr_orop_m,
                      vpr_vaginal = vpr_vaginal,
                      vpr_vulval = vpr_vulval,
                      vpr_penile = vpr_penile,
                      numb_tunnels = n_tunnel_size,
                      numb_state_tunnels = n_states_tunnels,
                      names_states_tunnels = v_names_states_tunnels,
                      list_tunnelstates = tunnel_states_list,
                      names_strat = v_names_str,
                      prob_healthy_dead_f = v_p_HD_f_g,
                      prob_healthy_dead_m = v_p_HD_m_g,
                      prob_healthy_cerv = v_p_HCC_g,
                      prob_healthy_vulv = v_p_HVC_g,
                      prob_healthy_vac = v_p_HVaC_g,
                      prob_healthy_anal_f = v_p_HAC_f_g,
                      prob_healthy_anal_m = v_p_HAC_m_g,
                      prob_healthy_orop_f = v_p_HOC_f_g,
                      prob_healthy_orop_m = v_p_HOC_m_g,
                      prob_healthy_pen = v_p_HPC_g,
                      prob_cerv_dead = v_p_CC_D,
                      prob_vulv_dead = v_p_VC_D,
                      prob_vac_dead  = v_p_VaC_D,
                      prob_anal_dead_f = v_p_AC_D_f,
                      prob_anal_dead_m = v_p_AC_D_m,
                      prob_orop_dead_f = v_p_OC_D_f,
                      prob_orop_dead_m = v_p_OC_D_m,
                      prob_pen_dead = v_p_PC_D,
                      cancer_tunnel_cerv = v_Cancer_tunnel_CC,
                      cancer_tunnel_vulv = v_Cancer_tunnel_VC,
                      cancer_tunnel_vag = v_Cancer_tunnel_VaC,
                      cancer_tunnel_anal = v_Cancer_tunnel_AC,
                      cancer_tunnel_orop = v_Cancer_tunnel_OC,
                      cancer_tunnel_pen = v_Cancer_tunnel_PC,
                      labour_part_5_14_f = 0.75,
                      labour_part_15_34_f = 0.833,
                      labour_part_35_64_f = 0.572,
                      labour_part_5_14_m = 0.753,
                      labour_part_15_34_m = 0.906,
                      labour_part_35_64_m = 0.676,
                      cost_productivity = c_prod_g,
                      cost_total_vaccine = p_vaccine_g,
                      cost_RIVER_train = c_RIVER_train_g,
                      cost_RIVER_comen = c_RIVER_comen_g,
                      reach_RIVER =r_RIVER,
                      cost_RIVER_hp = c_RIVER_hp_g,
                      cost_RIVER_mat = c_RIVER_mat_g,
                      numb_RIVER_sess = n_RIVER_sess,
                      cost_dead = 0,
                      cost_cerv_1 = c_CC_1_g,
                      cost_anal_1 = c_AC_1_g,
                      cost_orop_1 = c_OC_1_g,
                      cost_vulv_1 = c_VC_1_g,
                      cost_vag_1 = c_VaC_1_g,
                      cost_pen_1 = c_PC_1_g,
                      cost_cerv_dead = c_CC_d_g,
                      cost_anal_dead_f = c_AC_d_f_g,
                      cost_anal_dead_m = c_AC_d_m_g,
                      cost_orop_dead_f = c_OC_d_f_g,
                      cost_orop_dead_m = c_OC_d_m_g,
                      cost_vulv_dead = c_VC_d_g,
                      cost_vag_dead = c_VaC_d_g,
                      cost_pen_dead = c_PC_d_g,
                      cost_follow_cancer = c_follow_up,
                      cost_history_cancer = 0,
                      disutility_cerv_1 = du_CC1,
                      disutility_cerv_2 = du_CC2,
                      disutility_cerv_3 = du_CC3,
                      disutility_vulv_1 = du_VC1,
                      disutility_vulv_2 = du_VC2,
                      disutility_vulv_3 = du_VC3,
                      disutility_vag_1 = du_VaC1,
                      disutility_vag_2 = du_VaC2,
                      disutility_vag_3 = du_VaC3,
                      disutility_anal_1 = du_AC1,
                      disutility_anal_2 = du_AC2,
                      disutility_anal_3 = du_AC3,
                      disutility_orop_1 = du_OC1,
                      disutility_orop_2 = du_OC2,
                      disutility_orop_3 = du_OC3,
                      disutility_pen_1 = du_PC1,
                      disutility_pen_2 = du_PC2,
                      disutility_pen_3 = du_PC3,
                      disutility_history_cc = du_HC_cc,
                      disutility_history_oc = du_HC_oc,
                      disutility_history_vac = du_HC_vac,
                      utility_female_healthy = v_u_FH_g,
                      utility_male_healthy = v_u_MH_g,
                      utility_dead = u_Dead
)

parameters_GR_hp  <- modifyList(parameters_GR, list(cost_productivity = 0))

# Parameter list for scenario analysis (Pooled intervention effect)
parameters_GR_sen     <- modifyList(parameters_GR, list(intervention_effect = pooled_effect))
parameters_GR_hp_sen  <- modifyList(parameters_GR_hp, list(intervention_effect = pooled_effect))

# Parameter list for scenario analysis (Halving intervention costs)
parameters_GR_sen2     <- modifyList(parameters_GR, list(cost_RIVER_train = 0.5*c_RIVER_train_g, cost_RIVER_comen = 0.5*c_RIVER_comen_g, cost_RIVER_hp = 0.5*c_RIVER_hp_g, cost_RIVER_mat = 0.5*c_RIVER_mat_g))
parameters_GR_hp_sen2  <- modifyList(parameters_GR_hp, list(cost_RIVER_train = 0.5*c_RIVER_train_g, cost_RIVER_comen = 0.5*c_RIVER_comen_g, cost_RIVER_hp = 0.5*c_RIVER_hp_g, cost_RIVER_mat = 0.5*c_RIVER_mat_g))

#Sensitivity Analysis
df_params_owsa_g <- data.frame(pars = parameters_OWSA,       
                               min  =
                                 c(
                                   0.08, 1.41, 0.95, 4432, 96, 6192, 224, 0.56, 64, 48,
                                   6138.24, 3836.4, 4603.68, 6138.24, 6138.24, 3069.12, 15038.72, 14424.88, 14962, 15038.72, 14962,
                                   12736.88, 12736.88, 14962, 110.4, 0.696, 0.64, 0.16, 0.248, 0.472, 0.128, 0.2,
                                   0.2320, 0.2080, 0.2080, 0.1920, 0.1600, 0.1600, 0.2240, 0.2000, 0.2000, 0.2000,
                                   0.1680, 0.1680, 0.2720, 0.2640, 0.2640, 0.2320, 0.2080, 0.2080, 0.0640, 0.08, 0.048), # min parameter values
                               
                               max  = 
                                 c(
                                   0.12, 2.03, 0.99, 6648, 144, 9288, 336, 0.84, 96, 72,
                                   9207.36,5754.6, 6905.52, 9207.36, 9207.36, 4603.68, 22558.08, 21637.32, 22443, 22558.08, 22443,
                                   19105.32, 19105.32, 22443, 165.6, 1.00, 0.96, 0.24, 0.372, 0.708, 0.192, 0.3,
                                   0.3480, 0.3120, 0.3120, 0.2880, 0.2400, 0.2400, 0.3360, 0.3000, 0.3000, 0.3000,
                                   0.2520, 0.2520, 0.4080, 0.3960, 0.3960, 0.3480, 0.3120, 0.3120, 0.0960, 0.12, 0.072)  # max parameter values
)

owsa_GR  <- run_owsa_det(params_range  = df_params_owsa_g, # data.frame with parameters for OWSA 
                         params_basecase = parameters_GR,  # list with all parameters
                         nsamp           = 100,              # number of parameter values
                         FUN             = Model_Function,   # function to compute outputs
                         outcomes        = c("INMB"),        # output to do the OWSA on
                         strategies      = v_names_str)      # names of the strategies
