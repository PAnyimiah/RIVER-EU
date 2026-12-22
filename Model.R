Model_Function     <- function(parameters, verbose = TRUE) {
  
  with(as.list(parameters), {
    
    ## ---- cycle names ----
    names_trace <- as.character(0:numb_cycles)              # length = numb_cycles + 1
    names_trans <- as.character(1:numb_cycles)              # length = numb_cycles
    
    ## ---- basic checks ----
    stopifnot(
      length(names_trace) == numb_cycles + 1,
      length(names_trans) == numb_cycles,
      length(names_states_tunnels) == numb_state_tunnels,
      length(names_strat) == n_str
    )
    
    ## ---- age-specific labour participation rates ----
    age_trace <- initial_age + 0:numb_cycles
    
    labour_participation_rate_f <- ifelse(age_trace >= 5  & age_trace <= 14, labour_part_5_14_f,
                                          ifelse(age_trace >= 15 & age_trace <= 34, labour_part_15_34_f,
                                                 ifelse(age_trace >= 35 & age_trace <= 64, labour_part_35_64_f, 0)))
    
    labour_participation_rate_m <- ifelse(age_trace >= 5  & age_trace <= 14, labour_part_5_14_m,
                                          ifelse(age_trace >= 15 & age_trace <= 34, labour_part_15_34_m,
                                                 ifelse(age_trace >= 35 & age_trace <= 64, labour_part_35_64_m, 0)))
    
    stopifnot(
      length(labour_participation_rate_f) == numb_cycles + 1,
      length(labour_participation_rate_m) == numb_cycles + 1
    )
    
    ## Coverage after implementation of intervention
    coverage_RIVER       <- pmin(1, coverage_baseline * intervention_effect) * reach_RIVER
    coverage_RIVER.rest  <- (1 - reach_RIVER) * coverage_baseline
    coverage_RIVER_total <- coverage_RIVER + coverage_RIVER.rest
    
    ## Vaccine Effect
    vac_cerv_baseline   <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_cervical)
    vac_cerv_RIVER      <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_cervical)
    vac_anal_baseline   <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_anal)
    vac_anal_RIVER      <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_anal)
    vac_orop_f_baseline <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_orop_f)
    vac_orop_f_RIVER    <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_orop_f)
    vac_orop_m_baseline <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_orop_m)
    vac_orop_m_RIVER    <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_orop_m)
    vac_vag_baseline    <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_vaginal)
    vac_vag_RIVER       <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_vaginal)
    vac_vul_baseline    <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_vulval)
    vac_vul_RIVER       <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_vulval)
    vac_pen_baseline    <- 1 - (coverage_baseline    * vaccine_efficacy * vpr_penile)
    vac_pen_RIVER       <- 1 - (coverage_RIVER_total * vaccine_efficacy * vpr_penile)
    
    ## Probability of moving from healthy to cancer with vaccination
    prob_healthy_cerv_baseline   <- vac_cerv_baseline   * prob_healthy_cerv
    prob_healthy_cerv_RIVER      <- vac_cerv_RIVER      * prob_healthy_cerv
    prob_healthy_anal_f_baseline <- vac_anal_baseline   * prob_healthy_anal_f
    prob_healthy_anal_f_RIVER    <- vac_anal_RIVER      * prob_healthy_anal_f
    prob_healthy_anal_m_baseline <- vac_anal_baseline   * prob_healthy_anal_m
    prob_healthy_anal_m_RIVER    <- vac_anal_RIVER      * prob_healthy_anal_m
    prob_healthy_orop_f_baseline <- vac_orop_f_baseline * prob_healthy_orop_f
    prob_healthy_orop_f_RIVER    <- vac_orop_f_RIVER    * prob_healthy_orop_f
    prob_healthy_orop_m_baseline <- vac_orop_m_baseline * prob_healthy_orop_m
    prob_healthy_orop_m_RIVER    <- vac_orop_m_RIVER    * prob_healthy_orop_m
    prob_healthy_pen_baseline    <- vac_pen_baseline    * prob_healthy_pen
    prob_healthy_pen_RIVER       <- vac_pen_RIVER       * prob_healthy_pen
    prob_healthy_vac_baseline    <- vac_vag_baseline    * prob_healthy_vac
    prob_healthy_vac_RIVER       <- vac_vag_RIVER       * prob_healthy_vac
    prob_healthy_vulv_baseline   <- vac_vul_baseline    * prob_healthy_vulv
    prob_healthy_vulv_RIVER      <- vac_vul_RIVER       * prob_healthy_vulv
    
    
    ## History of cancer states
    v_hc_states <- c("HC_CC", "HC_VaC", "HC_VC", "HC_AC", "HC_OC", "HC_PC")
    
    ## =========================================================
    ## FEMALE MODEL
    ## =========================================================
    
    v_m_init_baseline_f <- c(
      population_female,
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, length(v_hc_states)), # HC_CC, HC_VaC, HC_VC, HC_AC, HC_OC, HC_PC
      0
    )
    
    m_M_tunnels_baseline_f <- matrix(
      0,
      nrow = numb_cycles + 1,
      ncol = numb_state_tunnels,
      dimnames = list(names_trace, names_states_tunnels)
    )
    m_M_tunnels_baseline_f[1, ] <- v_m_init_baseline_f
    m_M_tunnels_RIVER_f <- m_M_tunnels_baseline_f
    
    a_P_tunnels_baseline_f <- array(
      0,
      dim = c(numb_state_tunnels, numb_state_tunnels, numb_cycles),
      dimnames = list(names_states_tunnels, names_states_tunnels, names_trans)
    )
    
    ## from Healthy
    a_P_tunnels_baseline_f["H", "H", ]      <- (1 - prob_healthy_dead_f) *
      (1 - (prob_healthy_cerv_baseline + prob_healthy_vulv_baseline +
              prob_healthy_vac_baseline + prob_healthy_anal_f_baseline +
              prob_healthy_orop_f_baseline))
    a_P_tunnels_baseline_f["H", "CC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_cerv_baseline
    a_P_tunnels_baseline_f["H", "VC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_vulv_baseline
    a_P_tunnels_baseline_f["H", "VaC_1Yr",] <- (1 - prob_healthy_dead_f) * prob_healthy_vac_baseline
    a_P_tunnels_baseline_f["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_anal_f_baseline
    a_P_tunnels_baseline_f["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_orop_f_baseline
    a_P_tunnels_baseline_f["H", "PC_1Yr", ] <- 0
    a_P_tunnels_baseline_f["H", "D", ]      <- prob_healthy_dead_f
    
    ## cervical cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_f[cancer_tunnel_cerv[i], cancer_tunnel_cerv[i + 1], ] <- 1 - prob_cerv_dead[i]
      a_P_tunnels_baseline_f[cancer_tunnel_cerv[i], "D", ] <- prob_cerv_dead[i]
    }
    a_P_tunnels_baseline_f[cancer_tunnel_cerv[numb_tunnels], "HC_CC", ] <- 1 - prob_cerv_dead[numb_tunnels]
    a_P_tunnels_baseline_f[cancer_tunnel_cerv[numb_tunnels], "D",  ] <- prob_cerv_dead[numb_tunnels]
    
    ## vulval cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_f[cancer_tunnel_vulv[i], cancer_tunnel_vulv[i + 1], ] <- 1 - prob_vulv_dead[i]
      a_P_tunnels_baseline_f[cancer_tunnel_vulv[i], "D", ] <- prob_vulv_dead[i]
    }
    a_P_tunnels_baseline_f[cancer_tunnel_vulv[numb_tunnels], "HC_VC", ] <- 1 - prob_vulv_dead[numb_tunnels]
    a_P_tunnels_baseline_f[cancer_tunnel_vulv[numb_tunnels], "D",  ] <- prob_vulv_dead[numb_tunnels]
    
    ## vaginal cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_f[cancer_tunnel_vag[i], cancer_tunnel_vag[i + 1], ] <- 1 - prob_vac_dead[i]
      a_P_tunnels_baseline_f[cancer_tunnel_vag[i], "D", ] <- prob_vac_dead[i]
    }
    a_P_tunnels_baseline_f[cancer_tunnel_vag[numb_tunnels], "HC_VaC", ] <- 1 - prob_vac_dead[numb_tunnels]
    a_P_tunnels_baseline_f[cancer_tunnel_vag[numb_tunnels], "D",  ] <- prob_vac_dead[numb_tunnels]
    
    ## anal cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_f[cancer_tunnel_anal[i], cancer_tunnel_anal[i + 1], ] <- 1 - prob_anal_dead_f[i]
      a_P_tunnels_baseline_f[cancer_tunnel_anal[i], "D", ] <- prob_anal_dead_f[i]
    }
    a_P_tunnels_baseline_f[cancer_tunnel_anal[numb_tunnels], "HC_AC", ] <- 1 - prob_anal_dead_f[numb_tunnels]
    a_P_tunnels_baseline_f[cancer_tunnel_anal[numb_tunnels], "D",  ] <- prob_anal_dead_f[numb_tunnels]
    
    ## oropharyngeal cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_f[cancer_tunnel_orop[i], cancer_tunnel_orop[i + 1], ] <- 1 - prob_orop_dead_f[i]
      a_P_tunnels_baseline_f[cancer_tunnel_orop[i], "D", ] <- prob_orop_dead_f[i]
    }
    a_P_tunnels_baseline_f[cancer_tunnel_orop[numb_tunnels], "HC_OC", ] <- 1 - prob_orop_dead_f[numb_tunnels]
    a_P_tunnels_baseline_f[cancer_tunnel_orop[numb_tunnels], "D",  ] <- prob_orop_dead_f[numb_tunnels]
    
    ## penile cancer redundant in females
    for (i in 1:numb_tunnels) {
      a_P_tunnels_baseline_f[cancer_tunnel_pen[i], cancer_tunnel_pen[i], ] <- 1
    }
    
    ## HC and D
    
    for (hc_state in v_hc_states) {
      a_P_tunnels_baseline_f[hc_state, hc_state, ] <- 1 - prob_healthy_dead_f
      a_P_tunnels_baseline_f[hc_state, "D", ]      <- prob_healthy_dead_f
    }
    
    a_P_tunnels_baseline_f["D",  "D",  ] <- 1
    
    ## RIVER female
    a_P_tunnels_RIVER_f <- a_P_tunnels_baseline_f
    a_P_tunnels_RIVER_f["H", "H", ]      <- (1 - prob_healthy_dead_f) *
      (1 - (prob_healthy_cerv_RIVER + prob_healthy_vulv_RIVER +
              prob_healthy_vac_RIVER + prob_healthy_anal_f_RIVER +
              prob_healthy_orop_f_RIVER))
    a_P_tunnels_RIVER_f["H", "CC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_cerv_RIVER
    a_P_tunnels_RIVER_f["H", "VC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_vulv_RIVER
    a_P_tunnels_RIVER_f["H", "VaC_1Yr",] <- (1 - prob_healthy_dead_f) * prob_healthy_vac_RIVER
    a_P_tunnels_RIVER_f["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_anal_f_RIVER
    a_P_tunnels_RIVER_f["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_f) * prob_healthy_orop_f_RIVER
    
    l_a_P_tunnels_f <- list(a_P_tunnels_baseline_f, a_P_tunnels_RIVER_f)
    names(l_a_P_tunnels_f) <- names_strat
    
    check_transition_probability(a_P_tunnels_baseline_f, verbose = verbose)
    check_transition_probability(a_P_tunnels_RIVER_f,    verbose = verbose)
    check_sum_of_transition_array(a_P_tunnels_baseline_f, n_states = numb_state_tunnels, n_cycles = numb_cycles, verbose = verbose)
    check_sum_of_transition_array(a_P_tunnels_RIVER_f,    n_states = numb_state_tunnels, n_cycles = numb_cycles, verbose = verbose)
    
    for (t in 1:numb_cycles) {
      m_M_tunnels_baseline_f[t + 1, ] <- m_M_tunnels_baseline_f[t, ] %*% a_P_tunnels_baseline_f[, , t]
      m_M_tunnels_RIVER_f[t + 1, ]    <- m_M_tunnels_RIVER_f[t, ]    %*% a_P_tunnels_RIVER_f[, , t]
    }
    
    l_m_M_tunnels_f <- list(m_M_tunnels_baseline_f, m_M_tunnels_RIVER_f)
    names(l_m_M_tunnels_f) <- names_strat
    
    ## =========================================================
    ## MALE MODEL
    ## =========================================================
    
    v_m_init_baseline_m <- c(
      population_male,
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, numb_tunnels),
      rep(0, length(v_hc_states)), # HC_CC, HC_VaC, HC_VC, HC_AC, HC_OC, HC_PC
      0
    )
    
    m_M_tunnels_baseline_m <- matrix(
      0,
      nrow = numb_cycles + 1,
      ncol = numb_state_tunnels,
      dimnames = list(names_trace, names_states_tunnels)
    )
    m_M_tunnels_baseline_m[1, ] <- v_m_init_baseline_m
    m_M_tunnels_RIVER_m <- m_M_tunnels_baseline_m
    
    a_P_tunnels_baseline_m <- array(
      0,
      dim = c(numb_state_tunnels, numb_state_tunnels, numb_cycles),
      dimnames = list(names_states_tunnels, names_states_tunnels, names_trans)
    )
    
    ## from Healthy
    a_P_tunnels_baseline_m["H", "H", ]      <- (1 - prob_healthy_dead_m) *
      (1 - (prob_healthy_anal_m_baseline + prob_healthy_orop_m_baseline + prob_healthy_pen_baseline))
    a_P_tunnels_baseline_m["H", "CC_1Yr", ] <- 0
    a_P_tunnels_baseline_m["H", "VC_1Yr", ] <- 0
    a_P_tunnels_baseline_m["H", "VaC_1Yr",] <- 0
    a_P_tunnels_baseline_m["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_m) * prob_healthy_anal_m_baseline
    a_P_tunnels_baseline_m["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_m) * prob_healthy_orop_m_baseline
    a_P_tunnels_baseline_m["H", "PC_1Yr", ] <- (1 - prob_healthy_dead_m) * prob_healthy_pen_baseline
    a_P_tunnels_baseline_m["H", "D", ]      <- prob_healthy_dead_m
    
    ## redundant cancers in males
    for (i in 1:numb_tunnels) {
      a_P_tunnels_baseline_m[cancer_tunnel_cerv[i], cancer_tunnel_cerv[i], ] <- 1
      a_P_tunnels_baseline_m[cancer_tunnel_vulv[i], cancer_tunnel_vulv[i], ] <- 1
      a_P_tunnels_baseline_m[cancer_tunnel_vag[i],  cancer_tunnel_vag[i],  ] <- 1
    }
    
    ## anal cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_m[cancer_tunnel_anal[i], cancer_tunnel_anal[i + 1], ] <- 1 - prob_anal_dead_m[i]
      a_P_tunnels_baseline_m[cancer_tunnel_anal[i], "D", ] <- prob_anal_dead_m[i]
    }
    a_P_tunnels_baseline_m[cancer_tunnel_anal[numb_tunnels], "HC_AC", ] <- 1 - prob_anal_dead_m[numb_tunnels]
    a_P_tunnels_baseline_m[cancer_tunnel_anal[numb_tunnels], "D",  ] <- prob_anal_dead_m[numb_tunnels]
    
    ## oropharyngeal cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_m[cancer_tunnel_orop[i], cancer_tunnel_orop[i + 1], ] <- 1 - prob_orop_dead_m[i]
      a_P_tunnels_baseline_m[cancer_tunnel_orop[i], "D", ] <- prob_orop_dead_m[i]
    }
    a_P_tunnels_baseline_m[cancer_tunnel_orop[numb_tunnels], "HC_OC", ] <- 1 - prob_orop_dead_m[numb_tunnels]
    a_P_tunnels_baseline_m[cancer_tunnel_orop[numb_tunnels], "D",  ] <- prob_orop_dead_m[numb_tunnels]
    
    ## penile cancer
    for (i in 1:(numb_tunnels - 1)) {
      a_P_tunnels_baseline_m[cancer_tunnel_pen[i], cancer_tunnel_pen[i + 1], ] <- 1 - prob_pen_dead[i]
      a_P_tunnels_baseline_m[cancer_tunnel_pen[i], "D", ] <- prob_pen_dead[i]
    }
    a_P_tunnels_baseline_m[cancer_tunnel_pen[numb_tunnels], "HC_PC", ] <- 1 - prob_pen_dead[numb_tunnels]
    a_P_tunnels_baseline_m[cancer_tunnel_pen[numb_tunnels], "D",  ] <- prob_pen_dead[numb_tunnels]
    
    ## HC and D
    for (hc_state in v_hc_states) {
      a_P_tunnels_baseline_m[hc_state, hc_state, ] <- 1 - prob_healthy_dead_m
      a_P_tunnels_baseline_m[hc_state, "D", ]      <- prob_healthy_dead_m
    }
    
    a_P_tunnels_baseline_m["D",  "D",  ] <- 1
    
    ## RIVER male
    a_P_tunnels_RIVER_m <- a_P_tunnels_baseline_m
    a_P_tunnels_RIVER_m["H", "H", ]      <- (1 - prob_healthy_dead_m) *
      (1 - (prob_healthy_anal_m_RIVER + prob_healthy_orop_m_RIVER + prob_healthy_pen_RIVER))
    a_P_tunnels_RIVER_m["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_m) * prob_healthy_anal_m_RIVER
    a_P_tunnels_RIVER_m["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_m) * prob_healthy_orop_m_RIVER
    a_P_tunnels_RIVER_m["H", "PC_1Yr", ] <- (1 - prob_healthy_dead_m) * prob_healthy_pen_RIVER
    
    l_a_P_tunnels_m <- list(a_P_tunnels_baseline_m, a_P_tunnels_RIVER_m)
    names(l_a_P_tunnels_m) <- names_strat
    
    check_transition_probability(a_P_tunnels_baseline_m, verbose = verbose)
    check_transition_probability(a_P_tunnels_RIVER_m,    verbose = verbose)
    check_sum_of_transition_array(a_P_tunnels_baseline_m, n_states = numb_state_tunnels, n_cycles = numb_cycles, verbose = verbose)
    check_sum_of_transition_array(a_P_tunnels_RIVER_m,    n_states = numb_state_tunnels, n_cycles = numb_cycles, verbose = verbose)
    
    for (t in 1:numb_cycles) {
      m_M_tunnels_baseline_m[t + 1, ] <- m_M_tunnels_baseline_m[t, ] %*% a_P_tunnels_baseline_m[, , t]
      m_M_tunnels_RIVER_m[t + 1, ]    <- m_M_tunnels_RIVER_m[t, ]    %*% a_P_tunnels_RIVER_m[, , t]
    }
    
    l_m_M_tunnels_m <- list(m_M_tunnels_baseline_m, m_M_tunnels_RIVER_m)
    names(l_m_M_tunnels_m) <- names_strat
    
    ## =========================================================
    ## COSTS
    ## =========================================================
    
    cost_RIVER_fixed    <- cost_RIVER_train + cost_RIVER_comen
    RIVER_people        <- population * reach_RIVER
    RIVER_sessions      <- RIVER_people / numb_RIVER_sess
    cost_RIVER_variable <- RIVER_sessions * (cost_RIVER_hp + cost_RIVER_mat)
    cost_intervention   <- cost_RIVER_fixed + cost_RIVER_variable
    
    ## tunnel-state treatment/follow-up costs
    v_c_CC   <- c(cost_cerv_1, rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_CC)   <- cancer_tunnel_cerv
    v_c_AC_f <- c(cost_anal_1, rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_AC_f) <- cancer_tunnel_anal
    v_c_AC_m <- c(cost_anal_1, rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_AC_m) <- cancer_tunnel_anal
    v_c_OC_f <- c(cost_orop_1, rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_OC_f) <- cancer_tunnel_orop
    v_c_OC_m <- c(cost_orop_1, rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_OC_m) <- cancer_tunnel_orop
    v_c_PC   <- c(cost_pen_1,  rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_PC)   <- cancer_tunnel_pen
    v_c_VaC  <- c(cost_vag_1,  rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_VaC)  <- cancer_tunnel_vag
    v_c_VC   <- c(cost_vulv_1, rep(cost_follow_cancer, 4), rep(0, 5)); names(v_c_VC)   <- cancer_tunnel_vulv
    
    ## productivity losses from cancer death
    stopifnot(length(labour_participation_rate_f) == numb_cycles + 1)
    stopifnot(length(labour_participation_rate_m) == numb_cycles + 1)
    
    cost_prod_loss_f <- labour_participation_rate_f * cost_productivity
    cost_prod_loss_m <- labour_participation_rate_m * cost_productivity
    
    ## cost matrices for tunnel states
    m_c_CC <- matrix(rep(v_c_CC, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_CC) <- cancer_tunnel_cerv
    for (i in 1:numb_tunnels) {
      m_c_CC[, cancer_tunnel_cerv[i]] <- m_c_CC[, cancer_tunnel_cerv[i]] +
        prob_cerv_dead[i] * (cost_cerv_dead + cost_prod_loss_f)
    }
    
    m_c_VaC <- matrix(rep(v_c_VaC, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_VaC) <- cancer_tunnel_vag
    for (i in 1:numb_tunnels) {
      m_c_VaC[, cancer_tunnel_vag[i]] <- m_c_VaC[, cancer_tunnel_vag[i]] +
        prob_vac_dead[i] * (cost_vag_dead + cost_prod_loss_f)
    }
    
    m_c_VC <- matrix(rep(v_c_VC, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_VC) <- cancer_tunnel_vulv
    for (i in 1:numb_tunnels) {
      m_c_VC[, cancer_tunnel_vulv[i]] <- m_c_VC[, cancer_tunnel_vulv[i]] +
        prob_vulv_dead[i] * (cost_vulv_dead + cost_prod_loss_f)
    }
    
    m_c_AC_f <- matrix(rep(v_c_AC_f, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_AC_f) <- cancer_tunnel_anal
    for (i in 1:numb_tunnels) {
      m_c_AC_f[, cancer_tunnel_anal[i]] <- m_c_AC_f[, cancer_tunnel_anal[i]] +
        prob_anal_dead_f[i] * (cost_anal_dead_f + cost_prod_loss_f)
    }
    
    m_c_AC_m <- matrix(rep(v_c_AC_m, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_AC_m) <- cancer_tunnel_anal
    for (i in 1:numb_tunnels) {
      m_c_AC_m[, cancer_tunnel_anal[i]] <- m_c_AC_m[, cancer_tunnel_anal[i]] +
        prob_anal_dead_m[i] * (cost_anal_dead_m + cost_prod_loss_m)
    }
    
    m_c_OC_f <- matrix(rep(v_c_OC_f, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_OC_f) <- cancer_tunnel_orop
    for (i in 1:numb_tunnels) {
      m_c_OC_f[, cancer_tunnel_orop[i]] <- m_c_OC_f[, cancer_tunnel_orop[i]] +
        prob_orop_dead_f[i] * (cost_orop_dead_f + cost_prod_loss_f)
    }
    
    m_c_OC_m <- matrix(rep(v_c_OC_m, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_OC_m) <- cancer_tunnel_orop
    for (i in 1:numb_tunnels) {
      m_c_OC_m[, cancer_tunnel_orop[i]] <- m_c_OC_m[, cancer_tunnel_orop[i]] +
        prob_orop_dead_m[i] * (cost_orop_dead_m + cost_prod_loss_m)
    }
    
    m_c_PC <- matrix(rep(v_c_PC, each = numb_cycles + 1), nrow = numb_cycles + 1, byrow = FALSE)
    colnames(m_c_PC) <- cancer_tunnel_pen
    for (i in 1:numb_tunnels) {
      m_c_PC[, cancer_tunnel_pen[i]] <- m_c_PC[, cancer_tunnel_pen[i]] +
        prob_pen_dead[i] * (cost_pen_dead + cost_prod_loss_m)
    }
    
    # Cost Matrix for history of cancer states
    m_c_HC <- matrix(
      cost_history_cancer,
      nrow = numb_cycles + 1,
      ncol = length(v_hc_states),
      dimnames = list(names_trace, v_hc_states)
    )
    
    ## healthy / dead costs
    c_Healthy_baseline <- cost_total_vaccine * coverage_baseline
    c_Healthy_RIVER    <- cost_total_vaccine * coverage_RIVER_total
    
    v_c_Healthy_baseline <- rep(0, numb_cycles + 1)
    v_c_Healthy_RIVER    <- rep(0, numb_cycles + 1)
    # One-off vaccination cost at model start. It is added to the totals below,
    # outside the within-cycle correction: the Simpson weight at cycle 0 is 1/3,
    # so putting it in the cycle-0 row of H counted only a third of it.
    v_c_vaccine <- c(c_Healthy_baseline, c_Healthy_RIVER)
    
    v_c_D  <- rep(cost_dead, numb_cycles + 1)
    
    ## female cost matrices
    m_c_baseline_f <- cbind(
      H  = v_c_Healthy_baseline,
      m_c_CC, m_c_VaC, m_c_VC, m_c_AC_f, m_c_OC_f, m_c_PC,
      m_c_HC,
      D  = v_c_D
    )
    
    m_c_RIVER_f <- cbind(
      H  = v_c_Healthy_RIVER,
      m_c_CC, m_c_VaC, m_c_VC, m_c_AC_f, m_c_OC_f, m_c_PC,
      m_c_HC,
      D  = v_c_D
    )
    
    l_c_f <- list(m_c_baseline_f, m_c_RIVER_f)
    names(l_c_f) <- names_strat
    
    ## male cost matrices
    m_c_baseline_m <- cbind(
      H  = v_c_Healthy_baseline,
      m_c_CC, m_c_VaC, m_c_VC, m_c_AC_m, m_c_OC_m, m_c_PC,
      m_c_HC,
      D  = v_c_D
    )
    
    m_c_RIVER_m <- cbind(
      H  = v_c_Healthy_RIVER,
      m_c_CC, m_c_VaC, m_c_VC, m_c_AC_m, m_c_OC_m, m_c_PC,
      m_c_HC,
      D  = v_c_D
    )
    
    l_c_m <- list(m_c_baseline_m, m_c_RIVER_m)
    names(l_c_m) <- names_strat
    
    ## =========================================================
    ## UTILITIES
    ## =========================================================
    
    ## Healthy utility traces must match trace length
    utility_female_healthy_trace <- c(utility_female_healthy[1], utility_female_healthy)
    utility_male_healthy_trace   <- c(utility_male_healthy[1], utility_male_healthy)
    
    stopifnot(
      length(utility_female_healthy_trace) == numb_cycles + 1,
      length(utility_male_healthy_trace) == numb_cycles + 1
    )
    
    ## Empty utility matrices
    m_u_f <- matrix(
      0,
      nrow = numb_cycles + 1,
      ncol = numb_state_tunnels,
      dimnames = list(names_trace, names_states_tunnels)
    )
    
    m_u_m <- matrix(
      0,
      nrow = numb_cycles + 1,
      ncol = numb_state_tunnels,
      dimnames = list(names_trace, names_states_tunnels)
    )
    
    ## Female utilities
    m_u_f[, "H"]  <- utility_female_healthy_trace
    ## Female history-of-cancer utilities
    m_u_f[, "HC_CC"]  <- utility_female_healthy_trace - disutility_history_cc
    m_u_f[, "HC_VaC"] <- utility_female_healthy_trace - disutility_history_vac
    m_u_f[, "HC_VC"]  <- utility_female_healthy_trace - disutility_history_cc
    m_u_f[, "HC_AC"]  <- utility_female_healthy_trace - disutility_history_cc
    m_u_f[, "HC_OC"]  <- utility_female_healthy_trace - disutility_history_oc
    m_u_f[, "HC_PC"]  <- utility_female_healthy_trace - disutility_history_cc
    m_u_f[, "D"]  <- utility_dead
    
    for (j in 1:numb_tunnels) {
      if (j == 1) {
        m_u_f[, cancer_tunnel_cerv[j]] <- utility_female_healthy_trace - disutility_cerv_1
        m_u_f[, cancer_tunnel_vulv[j]] <- utility_female_healthy_trace - disutility_vulv_1
        m_u_f[, cancer_tunnel_vag[j]]  <- utility_female_healthy_trace - disutility_vag_1
        m_u_f[, cancer_tunnel_anal[j]] <- utility_female_healthy_trace - disutility_anal_1
        m_u_f[, cancer_tunnel_orop[j]] <- utility_female_healthy_trace - disutility_orop_1
      } else if (j == 2) {
        m_u_f[, cancer_tunnel_cerv[j]] <- utility_female_healthy_trace - disutility_cerv_2
        m_u_f[, cancer_tunnel_vulv[j]] <- utility_female_healthy_trace - disutility_vulv_2
        m_u_f[, cancer_tunnel_vag[j]]  <- utility_female_healthy_trace - disutility_vag_2
        m_u_f[, cancer_tunnel_anal[j]] <- utility_female_healthy_trace - disutility_anal_2
        m_u_f[, cancer_tunnel_orop[j]] <- utility_female_healthy_trace - disutility_orop_2
      } else if (j == 3) {
        m_u_f[, cancer_tunnel_cerv[j]] <- utility_female_healthy_trace - disutility_cerv_3
        m_u_f[, cancer_tunnel_vulv[j]] <- utility_female_healthy_trace - disutility_vulv_3
        m_u_f[, cancer_tunnel_vag[j]]  <- utility_female_healthy_trace - disutility_vag_3
        m_u_f[, cancer_tunnel_anal[j]] <- utility_female_healthy_trace - disutility_anal_3
        m_u_f[, cancer_tunnel_orop[j]] <- utility_female_healthy_trace - disutility_orop_3
      } else {
        m_u_f[, cancer_tunnel_cerv[j]] <- utility_female_healthy_trace - disutility_history_cc
        m_u_f[, cancer_tunnel_vulv[j]] <- utility_female_healthy_trace - disutility_history_cc
        m_u_f[, cancer_tunnel_vag[j]]  <- utility_female_healthy_trace - disutility_history_vac
        m_u_f[, cancer_tunnel_anal[j]] <- utility_female_healthy_trace - disutility_history_cc
        m_u_f[, cancer_tunnel_orop[j]] <- utility_female_healthy_trace - disutility_history_oc
      }
    }
    
    ## Penile cancer is redundant in females (but matrix still needs those columns)
    for (j in 1:numb_tunnels) {
      if (j == 1) {
        m_u_f[, cancer_tunnel_pen[j]] <- utility_female_healthy_trace - disutility_pen_1
      } else if (j == 2) {
        m_u_f[, cancer_tunnel_pen[j]] <- utility_female_healthy_trace - disutility_pen_2
      } else if (j == 3) {
        m_u_f[, cancer_tunnel_pen[j]] <- utility_female_healthy_trace - disutility_pen_3
      } else {
        m_u_f[, cancer_tunnel_pen[j]] <- utility_female_healthy_trace - disutility_history_cc
      }
    }
    
    ## Male utilities
    m_u_m[, "H"]  <- utility_male_healthy_trace
    m_u_m[, "HC_CC"]  <- utility_male_healthy_trace - disutility_history_cc     
    m_u_m[, "HC_VaC"] <- utility_male_healthy_trace - disutility_history_vac   
    m_u_m[, "HC_VC"]  <- utility_male_healthy_trace - disutility_history_cc     
    m_u_m[, "HC_AC"]  <- utility_male_healthy_trace - disutility_history_cc
    m_u_m[, "HC_OC"]  <- utility_male_healthy_trace - disutility_history_oc
    m_u_m[, "HC_PC"]  <- utility_male_healthy_trace - disutility_history_cc
    m_u_m[, "D"]  <- utility_dead
    
    for (j in 1:numb_tunnels) {
      ## Cervical / vaginal / vulval are redundant in males (but still need columns)
      if (j == 1) {
        m_u_m[, cancer_tunnel_cerv[j]] <- utility_male_healthy_trace - disutility_cerv_1
        m_u_m[, cancer_tunnel_vulv[j]] <- utility_male_healthy_trace - disutility_vulv_1
        m_u_m[, cancer_tunnel_vag[j]]  <- utility_male_healthy_trace - disutility_vag_1
        m_u_m[, cancer_tunnel_anal[j]] <- utility_male_healthy_trace - disutility_anal_1
        m_u_m[, cancer_tunnel_orop[j]] <- utility_male_healthy_trace - disutility_orop_1
        m_u_m[, cancer_tunnel_pen[j]]  <- utility_male_healthy_trace - disutility_pen_1
      } else if (j == 2) {
        m_u_m[, cancer_tunnel_cerv[j]] <- utility_male_healthy_trace - disutility_cerv_2
        m_u_m[, cancer_tunnel_vulv[j]] <- utility_male_healthy_trace - disutility_vulv_2
        m_u_m[, cancer_tunnel_vag[j]]  <- utility_male_healthy_trace - disutility_vag_2
        m_u_m[, cancer_tunnel_anal[j]] <- utility_male_healthy_trace - disutility_anal_2
        m_u_m[, cancer_tunnel_orop[j]] <- utility_male_healthy_trace - disutility_orop_2
        m_u_m[, cancer_tunnel_pen[j]]  <- utility_male_healthy_trace - disutility_pen_2
      } else if (j == 3) {
        m_u_m[, cancer_tunnel_cerv[j]] <- utility_male_healthy_trace - disutility_cerv_3
        m_u_m[, cancer_tunnel_vulv[j]] <- utility_male_healthy_trace - disutility_vulv_3
        m_u_m[, cancer_tunnel_vag[j]]  <- utility_male_healthy_trace - disutility_vag_3
        m_u_m[, cancer_tunnel_anal[j]] <- utility_male_healthy_trace - disutility_anal_3
        m_u_m[, cancer_tunnel_orop[j]] <- utility_male_healthy_trace - disutility_orop_3
        m_u_m[, cancer_tunnel_pen[j]]  <- utility_male_healthy_trace - disutility_pen_3
      } else {
        m_u_m[, cancer_tunnel_cerv[j]] <- utility_male_healthy_trace - disutility_history_cc
        m_u_m[, cancer_tunnel_vulv[j]] <- utility_male_healthy_trace - disutility_history_cc
        m_u_m[, cancer_tunnel_vag[j]]  <- utility_male_healthy_trace - disutility_history_vac
        m_u_m[, cancer_tunnel_anal[j]] <- utility_male_healthy_trace - disutility_history_cc
        m_u_m[, cancer_tunnel_orop[j]] <- utility_male_healthy_trace - disutility_history_oc
        m_u_m[, cancer_tunnel_pen[j]]  <- utility_male_healthy_trace - disutility_history_cc
      }
    }
    
    ## applying cycle length
    m_u_f <- m_u_f * cycle_length
    m_u_m <- m_u_m * cycle_length
    
    
    
    stopifnot(identical(colnames(m_M_tunnels_baseline_f), colnames(m_c_baseline_f)))
    stopifnot(identical(colnames(m_M_tunnels_RIVER_f),    colnames(m_c_RIVER_f)))
    stopifnot(identical(colnames(m_M_tunnels_baseline_m), colnames(m_c_baseline_m)))
    stopifnot(identical(colnames(m_M_tunnels_RIVER_m),    colnames(m_c_RIVER_m)))
    
    stopifnot(identical(colnames(m_c_baseline_f), names_states_tunnels))
    stopifnot(identical(colnames(m_c_RIVER_f),    names_states_tunnels))
    stopifnot(identical(colnames(m_c_baseline_m), names_states_tunnels))
    stopifnot(identical(colnames(m_c_RIVER_m),    names_states_tunnels))
    
    stopifnot(identical(colnames(m_u_f), names_states_tunnels))
    stopifnot(identical(colnames(m_u_m), names_states_tunnels))
    
    ## =========================================================
    ## DISCOUNTING / WCC
    ## =========================================================
    
    v_dwc <- 1 / ((1 + (discount_costs   * cycle_length)) ^ (0:numb_cycles))
    v_dwe <- 1 / ((1 + (discount_effects * cycle_length)) ^ (0:numb_cycles))
    v_wcc <- gen_wcc(n_cycles = numb_cycles, method = "Simpson1/3")
    
    ## =========================================================
    ## TOTAL COSTS / QALYS
    ## =========================================================
    
    v_tot_qaly_f <- v_tot_cost_f <- numeric(n_str)
    names(v_tot_qaly_f) <- names(v_tot_cost_f) <- names_strat
    
    for (i in 1:n_str) {
      m_c_f <- l_c_f[[i]]
      v_cost_str_f <- rowSums(l_m_M_tunnels_f[[i]] * m_c_f)
      v_qaly_str_f <- rowSums(l_m_M_tunnels_f[[i]] * m_u_f)
      v_tot_cost_f[i] <- t(v_cost_str_f) %*% (v_dwc * v_wcc) +
        l_m_M_tunnels_f[[i]][1, "H"] * v_c_vaccine[i]
      v_tot_qaly_f[i] <- t(v_qaly_str_f) %*% (v_dwe * v_wcc)
    }
    
    v_tot_qaly_m <- v_tot_cost_m <- numeric(n_str)
    names(v_tot_qaly_m) <- names(v_tot_cost_m) <- names_strat
    
    for (i in 1:n_str) {
      m_c_m <- l_c_m[[i]]
      v_cost_str_m <- rowSums(l_m_M_tunnels_m[[i]] * m_c_m)
      v_qaly_str_m <- rowSums(l_m_M_tunnels_m[[i]] * m_u_m)
      v_tot_cost_m[i] <- t(v_cost_str_m) %*% (v_dwc * v_wcc) +
        l_m_M_tunnels_m[[i]][1, "H"] * v_c_vaccine[i]
      v_tot_qaly_m[i] <- t(v_qaly_str_m) %*% (v_dwe * v_wcc)
    }
    
    ## add intervention cost to RIVER-EU arm
    v_tot_cost_f[2] <- v_tot_cost_f[2] + cost_intervention
    
    ## combine male + female
    v_tot_cost <- v_tot_cost_f + v_tot_cost_m
    v_tot_qaly <- v_tot_qaly_f + v_tot_qaly_m
    
    ## NMB
    v_nmb <- v_tot_qaly * CE_threshold - v_tot_cost
    
    ## CE table
    df_ce <- data.frame(
      Strategy = v_names_str,
      Cost     = v_tot_cost,
      Effect   = v_tot_qaly,
      NMB      = v_nmb
    )
    
    df_ce$Inc_Cost <- df_ce$Cost   - df_ce$Cost[1]
    df_ce$Inc_Eff  <- df_ce$Effect - df_ce$Effect[1]
    df_ce$ICER     <- ifelse(df_ce$Inc_Cost / df_ce$Inc_Eff <= 0, NA, df_ce$Inc_Cost / df_ce$Inc_Eff)
    df_ce$INMB     <- df_ce$NMB - df_ce$NMB[1]
    
    return(df_ce)
  })
}
