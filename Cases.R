
Cancer_Cases <- function(parameters, verbose = TRUE) {
  
  with(as.list(parameters), {
    
    ## ---- cycle names ----
    names_trace <- as.character(0:numb_cycles)   # length = numb_cycles + 1
    names_trans <- as.character(1:numb_cycles)   # length = numb_cycles
    
    ## ---- helper for transition-length vectors ----
    to_trans <- function(x, n_cycles) {
      if (length(x) == 1) {
        rep(x, n_cycles)
      } else if (length(x) == n_cycles) {
        x
      } else if (length(x) == n_cycles + 1) {
        x[-1]
      } else {
        stop("Transition vector must have length 1, numb_cycles, or numb_cycles + 1.")
      }
    }
    
    ## ---- basic checks ----
    stopifnot(
      length(names_trace) == numb_cycles + 1,
      length(names_trans) == numb_cycles,
      length(names_states_tunnels) == numb_state_tunnels,
      length(names_strat) == n_str
    )
    
    ## Healthy death probabilities must match transition length
    prob_healthy_dead_f_trans <- to_trans(prob_healthy_dead_f, numb_cycles)
    prob_healthy_dead_m_trans <- to_trans(prob_healthy_dead_m, numb_cycles)
    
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
    
    ## Healthy-with-history states, one per cancer type (matches Model.R)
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
      0                            # D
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
    a_P_tunnels_baseline_f["H", "H", ]      <- (1 - prob_healthy_dead_f_trans) *
      (1 - (prob_healthy_cerv_baseline + prob_healthy_vulv_baseline +
              prob_healthy_vac_baseline + prob_healthy_anal_f_baseline +
              prob_healthy_orop_f_baseline))
    a_P_tunnels_baseline_f["H", "CC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_cerv_baseline
    a_P_tunnels_baseline_f["H", "VC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_vulv_baseline
    a_P_tunnels_baseline_f["H", "VaC_1Yr",] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_vac_baseline
    a_P_tunnels_baseline_f["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_anal_f_baseline
    a_P_tunnels_baseline_f["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_orop_f_baseline
    a_P_tunnels_baseline_f["H", "PC_1Yr", ] <- 0
    a_P_tunnels_baseline_f["H", "D", ]      <- prob_healthy_dead_f_trans
    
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
      a_P_tunnels_baseline_f[hc_state, hc_state, ] <- 1 - prob_healthy_dead_f_trans
      a_P_tunnels_baseline_f[hc_state, "D",      ] <- prob_healthy_dead_f_trans
    }
    a_P_tunnels_baseline_f["D",  "D",  ] <- 1
    
    ## RIVER female
    a_P_tunnels_RIVER_f <- a_P_tunnels_baseline_f
    a_P_tunnels_RIVER_f["H", "H", ]      <- (1 - prob_healthy_dead_f_trans) *
      (1 - (prob_healthy_cerv_RIVER + prob_healthy_vulv_RIVER +
              prob_healthy_vac_RIVER + prob_healthy_anal_f_RIVER +
              prob_healthy_orop_f_RIVER))
    a_P_tunnels_RIVER_f["H", "CC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_cerv_RIVER
    a_P_tunnels_RIVER_f["H", "VC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_vulv_RIVER
    a_P_tunnels_RIVER_f["H", "VaC_1Yr",] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_vac_RIVER
    a_P_tunnels_RIVER_f["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_anal_f_RIVER
    a_P_tunnels_RIVER_f["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_f_trans) * prob_healthy_orop_f_RIVER
    
    l_a_P_tunnels_f <- list(a_P_tunnels_baseline_f, a_P_tunnels_RIVER_f)
    names(l_a_P_tunnels_f) <- names_strat
    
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
      0                            # D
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
    a_P_tunnels_baseline_m["H", "H", ]      <- (1 - prob_healthy_dead_m_trans) *
      (1 - (prob_healthy_anal_m_baseline + prob_healthy_orop_m_baseline + prob_healthy_pen_baseline))
    a_P_tunnels_baseline_m["H", "CC_1Yr", ] <- 0
    a_P_tunnels_baseline_m["H", "VC_1Yr", ] <- 0
    a_P_tunnels_baseline_m["H", "VaC_1Yr",] <- 0
    a_P_tunnels_baseline_m["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_m_trans) * prob_healthy_anal_m_baseline
    a_P_tunnels_baseline_m["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_m_trans) * prob_healthy_orop_m_baseline
    a_P_tunnels_baseline_m["H", "PC_1Yr", ] <- (1 - prob_healthy_dead_m_trans) * prob_healthy_pen_baseline
    a_P_tunnels_baseline_m["H", "D", ]      <- prob_healthy_dead_m_trans
    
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
      a_P_tunnels_baseline_m[hc_state, hc_state, ] <- 1 - prob_healthy_dead_m_trans
      a_P_tunnels_baseline_m[hc_state, "D",      ] <- prob_healthy_dead_m_trans
    }
    a_P_tunnels_baseline_m["D",  "D",  ] <- 1
    
    ## RIVER male
    a_P_tunnels_RIVER_m <- a_P_tunnels_baseline_m
    a_P_tunnels_RIVER_m["H", "H", ]      <- (1 - prob_healthy_dead_m_trans) *
      (1 - (prob_healthy_anal_m_RIVER + prob_healthy_orop_m_RIVER + prob_healthy_pen_RIVER))
    a_P_tunnels_RIVER_m["H", "AC_1Yr", ] <- (1 - prob_healthy_dead_m_trans) * prob_healthy_anal_m_RIVER
    a_P_tunnels_RIVER_m["H", "OC_1Yr", ] <- (1 - prob_healthy_dead_m_trans) * prob_healthy_orop_m_RIVER
    a_P_tunnels_RIVER_m["H", "PC_1Yr", ] <- (1 - prob_healthy_dead_m_trans) * prob_healthy_pen_RIVER
    
    l_a_P_tunnels_m <- list(a_P_tunnels_baseline_m, a_P_tunnels_RIVER_m)
    names(l_a_P_tunnels_m) <- names_strat
    
    for (t in 1:numb_cycles) {
      m_M_tunnels_baseline_m[t + 1, ] <- m_M_tunnels_baseline_m[t, ] %*% a_P_tunnels_baseline_m[, , t]
      m_M_tunnels_RIVER_m[t + 1, ]    <- m_M_tunnels_RIVER_m[t, ]    %*% a_P_tunnels_RIVER_m[, , t]
    }
    
    l_m_M_tunnels_m <- list(m_M_tunnels_baseline_m, m_M_tunnels_RIVER_m)
    names(l_m_M_tunnels_m) <- names_strat
    
    ## =========================================================
    ## TOTAL CANCER CASES PER STRATEGY
    ## =========================================================
    
    i_H    <- which(names_states_tunnels == "H")
    i_CC1  <- which(names_states_tunnels == "CC_1Yr")
    i_VC1  <- which(names_states_tunnels == "VC_1Yr")
    i_VaC1 <- which(names_states_tunnels == "VaC_1Yr")
    i_AC1  <- which(names_states_tunnels == "AC_1Yr")
    i_OC1  <- which(names_states_tunnels == "OC_1Yr")
    i_PC1  <- which(names_states_tunnels == "PC_1Yr")
    
    results <- matrix(
      0,
      nrow = n_str,
      ncol = 6,
      dimnames = list(
        names_strat,
        c("Cervical", "Vulval", "Vaginal", "Anal", "Oropharyngeal", "Penile")
      )
    )
    
    for (s in 1:n_str) {
      cases_cc  <- 0
      cases_vc  <- 0
      cases_vac <- 0
      cases_ac  <- 0
      cases_oc  <- 0
      cases_pc  <- 0
      
      trans_f <- l_a_P_tunnels_f[[s]]
      trans_m <- l_a_P_tunnels_m[[s]]
      
      for (t in 1:numb_cycles) {
        pop_H_f <- l_m_M_tunnels_f[[s]][t, i_H]
        pop_H_m <- l_m_M_tunnels_m[[s]][t, i_H]
        
        cases_cc  <- cases_cc  + pop_H_f * trans_f[i_H, i_CC1,  t] + pop_H_m * trans_m[i_H, i_CC1,  t]
        cases_vc  <- cases_vc  + pop_H_f * trans_f[i_H, i_VC1,  t] + pop_H_m * trans_m[i_H, i_VC1,  t]
        cases_vac <- cases_vac + pop_H_f * trans_f[i_H, i_VaC1, t] + pop_H_m * trans_m[i_H, i_VaC1, t]
        cases_ac  <- cases_ac  + pop_H_f * trans_f[i_H, i_AC1,  t] + pop_H_m * trans_m[i_H, i_AC1,  t]
        cases_oc  <- cases_oc  + pop_H_f * trans_f[i_H, i_OC1,  t] + pop_H_m * trans_m[i_H, i_OC1,  t]
        cases_pc  <- cases_pc  + pop_H_f * trans_f[i_H, i_PC1,  t] + pop_H_m * trans_m[i_H, i_PC1,  t]
      }
      
      results[s, "Cervical"]      <- cases_cc
      results[s, "Vulval"]        <- cases_vc
      results[s, "Vaginal"]       <- cases_vac
      results[s, "Anal"]          <- cases_ac
      results[s, "Oropharyngeal"] <- cases_oc
      results[s, "Penile"]        <- cases_pc
    }
    
    return(as.data.frame(results))
  })
}

