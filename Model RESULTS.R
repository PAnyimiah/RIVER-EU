##NETHERLANDS
#Incremental cost effectiveness ratio - Moroccan Community
ICER_NL_m <- Model_Function(parameters = parameters_NL_m)
ICER_NL_m

basecase_inmb_m <- ICER_NL_m$INMB[2]
# Health care perspective
ICER_NL_m_hp <- Model_Function(parameters = parameters_NL_m_hp)
ICER_NL_m_hp


#Incremental cost effectiveness ratio - Turkish Community
ICER_NL_t <- Model_Function(parameters = parameters_NL_t)
ICER_NL_t

basecase_inmb_t <- ICER_NL_t$INMB[2]
# Health care perspective
ICER_NL_t_hp <- Model_Function(parameters = parameters_NL_t_hp)
ICER_NL_t_hp


# Cases - Moroccan Community
cases_m   <- Cancer_Cases(parameters_NL_m)
cases_m

# Cases - Turkish Community
cases_t   <- Cancer_Cases(parameters_NL_t)
cases_t



# Mortality - Moroccan Community
deaths_m   <- Cancer_Mortality(parameters_NL_m)
deaths_m

# Mortality - Turkish Community
deaths_t   <- Cancer_Mortality(parameters_NL_t)
deaths_t


##POLAND
#Incremental cost-effectiveness ratio - Ukrainian migrants in Poland
ICER_PL <- Model_Function(parameters = parameters_PL)
ICER_PL

basecase_inmb_p <- ICER_PL$INMB[2]
# Health care perspective
ICER_PL_hp <- Model_Function(parameters = parameters_PL_hp)
ICER_PL_hp

# Cases 
cases_P   <- Cancer_Cases(parameters_PL)
cases_P

# Mortality 
deaths_P   <- Cancer_Mortality(parameters_PL)
deaths_P



##Slovakia
#Incremental cost-effectiveness ratio - Marginalised Roma Community
ICER_SL <- Model_Function(parameters = parameters_SL)
ICER_SL

basecase_inmb_s <- ICER_SL$INMB[2]

# Health care perspective
ICER_SL_hp <- Model_Function(parameters = parameters_SL_hp)
ICER_SL_hp

# Cases 
cases_S   <- Cancer_Cases(parameters = parameters_SL)
cases_S

# Mortality 
deaths_S   <- Cancer_Mortality(parameters_SL)
deaths_S


##Greece
#Incremental cost-effectiveness ratio - Marginalised Roma Community
ICER_GR <- Model_Function(parameters = parameters_GR)
ICER_GR

basecase_inmb_g <- ICER_GR$INMB[2]
# Health care perspective
ICER_GR_hp <- Model_Function(parameters = parameters_GR_hp)
ICER_GR_hp

# Cases 
cases_GR   <- Cancer_Cases(parameters = parameters_GR)
cases_GR

# Mortality 
deaths_GR   <- Cancer_Mortality(parameters_GR)
deaths_GR



################################################################################
# Scenario Analysis
################################################################################
# Netherlands
# Moroccan Community
ICER_NL_m_sen <- Model_Function(parameters = parameters_NL_m_sen)
ICER_NL_m_sen

ICER_NL_m_hp_sen <- Model_Function(parameters = parameters_NL_m_hp_sen)
ICER_NL_m_hp_sen

# Turkish Community
ICER_NL_t_sen <- Model_Function(parameters = parameters_NL_t_sen)
ICER_NL_t_sen

ICER_NL_t_hp_sen <- Model_Function(parameters = parameters_NL_t_hp_sen)
ICER_NL_t_hp_sen

# Slovakia
ICER_SL_sen <- Model_Function(parameters = parameters_SL_sen)
ICER_SL_sen

ICER_SL_hp_sen <- Model_Function(parameters = parameters_SL_hp_sen)
ICER_SL_hp_sen

# Poland
ICER_PL_sen <- Model_Function(parameters = parameters_PL_sen)
ICER_PL_sen

ICER_PL_hp_sen <- Model_Function(parameters = parameters_PL_hp_sen)
ICER_PL_hp_sen

# Greece
ICER_GR_sen <- Model_Function(parameters = parameters_GR_sen)
ICER_GR_sen

ICER_GR_hp_sen <- Model_Function(parameters = parameters_GR_hp_sen)
ICER_GR_hp_sen

# Greece Scenario 2
ICER_GR_sen2 <- Model_Function(parameters = parameters_GR_sen2)
ICER_GR_sen2

ICER_GR_hp_sen2 <- Model_Function(parameters = parameters_GR_hp_sen2)
ICER_GR_hp_sen2
