
rm(list=ls())

library(stargazer)
library(haven)
library(dplyr)
library(gridExtra)
library(sandwich)
library(lmtest)
library(ggplot2)
library(rdrobust)
library(plm)
###


d <- read_dta("file.dta")

#In data we put only legislature 12, 13, 14, that's what we need for now
data = d %>%  filter(legislature %in% c(12, 13, 14))

#We need to know if candidates switched between proportionaò and majoritarian, we group by uid (politician) 
#and add a column that takes value 1 if the politician has switched
data = data %>% group_by(uid) %>% mutate(is_switcher = if_else(n_distinct(maj_election) > 1, 1, 0))
attach(data)
#----------------------- Table 1 ------------------------------------------------



# Define variables we need for Table 1
vars = c("male", "age", "years_school", "dif_reg_res", "past_appointment_local", 
          "past_pol_national", "fresh2", "incumbent_reg_bis", "is_switcher","right5", 
          "past_appointment_parl", "clerk", "lawyer", "director", "pol2", 
          "entrepreneur", "teacher", "selfemp", "physician")

l = length(vars)
#Here we will store the values for the first table
mean_maj_vec = numeric(length(vars))
mean_prop_vec = numeric(length(vars))
diff_vec = character(length(vars)) #Character because we will add the stars

#Loop for each column (variable)
for (i in 1:l) {
  var = vars[i]
  #Store the data of i-th column separated into majoritarian and proportional
  maj_data = data[[var]][data$maj_election == 1]
  prop_data = data[[var]][data$maj_election == 0]
  #Mean of each group, na.rm = TRUE removes the NAs, without this the result is NA
  m_maj = mean(maj_data, na.rm = TRUE)
  m_prop = mean(prop_data, na.rm = TRUE)
  #Store the means of the i-th variable into the vectors we created before
  mean_maj_vec[i] = round(m_maj,3)
  mean_prop_vec[i] = round(m_prop,3)
  #Wilcox test to see if the difference is statistically different
  w_test = wilcox.test(maj_data, prop_data)
  p_val = w_test$p.value   #Get p-value
  diff =  m_prop- m_maj    #Difference of the means 
  
  #Based on the p-value put the stars, firstly we check if p-value is different from NA, 1 NA ruins everything, I tried
  stars = ""
  if (!is.na(p_val)){
    if (p_val < 0.01) {
      stars = "***"
    } else if (p_val < 0.05) {
      stars = "**"
    } else if (p_val < 0.1) {
      stars = "*"
    }
  }
  #Store the difference of means with the added stars in the vector
  diff_vec[i] = paste0(round(diff, 3), stars)
}

#This is the info we show on the table
table_1 = data.frame(
  #These are the variables names as shown in Table 1 from the paper
  Variable = c("Male","Age","Years of schooling","Different residence","Local government experience","National politician","Freshman","Incumbent","Switching","Center-right","Parliament appointment","Clerk","Lawyer", "Executive","Politician","Entrepreneur","Teacher","Self employed","Physician"),
  #Put the means of both groups
  Proportional = mean_prop_vec,
  Majoritarian = mean_maj_vec,
  Difference = diff_vec
)

#To calculate the observations in each group
n_maj = sum(data$maj_election == 1, na.rm = TRUE)
n_prop = sum(data$maj_election == 0, na.rm = TRUE)
#To add the last row (observations)
obs_row = data.frame(
  Variable = "Observations",
  Majoritarian = n_maj,
  Proportional = n_prop,
  Difference = "" )
#Add the last row to the table and print the table
table_1 = rbind(table_1, obs_row)
stargazer(table_1, type = "text", summary = FALSE, rownames = FALSE,
          title = "Table 1: Pretreatment Characteristics by Electoral Rule")






#----------------------------- Table 2 -------------------------------------------------

# Define the variables for Table 2 just the bills part
vars_t2 = c("bills_prop",
             "bills_prop_1",
             "bills_prop_last",
             "bills_prop_distr_perc", 
             "bills_prop_distr_perc_1", 
             "bills_prop_distr_perc_last"
             )

# Define the labels for the table rows just the bills part
labels_t2 = c("No. of Bills",
               "No. of Bills (first year)",
               "No. of Bills (last year)",
               "Share of targeted bills", 
               "Share of targeted bills (first year)", 
               "Share of targeted bills (last year)")

l_t2 = length(vars_t2)

# Create vectors to store results
mean_maj_vec_t2 = numeric(l_t2)
mean_prop_vec_t2 = numeric(l_t2)
diff_vec_t2 = character(l_t2)

# Loop through each variable to calculate means and significance
for (i in 1:l_t2) {
  var = vars_t2[i]
  
  # Separate data into Majoritarian (1) and Proportional (0)
  maj_data = data[[var]][data$maj_election == 1]
  prop_data = data[[var]][data$maj_election == 0]
  
  # Calculate Means (removing NAs)
  m_maj = mean(maj_data, na.rm = TRUE)
  m_prop = mean(prop_data, na.rm = TRUE)
  
  # Store rounded means
  mean_maj_vec_t2[i] = round(m_maj, 3)
  mean_prop_vec_t2[i] = round(m_prop, 3)
  
  # Calculate Difference (Proportional - Majoritarian) to match your Table 1 logic
  diff = m_prop - m_maj
  
  # Perform T-test for significance (Standard for continuous outcomes)
  t_test_res = t.test(prop_data, maj_data)
  p_val = t_test_res$p.value
  
  # Add stars based on p-value
  stars = ""
  if (!is.na(p_val)) {
    if (p_val < 0.01) {
      stars = "***"
    } else if (p_val < 0.05) {
      stars = "**"
    } else if (p_val < 0.1) {
      stars = "*"
    }
  }
  
  # Store formatted difference
  diff_vec_t2[i] = paste0(round(diff, 3), stars)
}

#  Create the Dataframe for Table 2 just the bills part
table_2 = data.frame(
  Variable = labels_t2,
  Proportional = mean_prop_vec_t2,
  Majoritarian = mean_maj_vec_t2,
  Difference = diff_vec_t2
)

# Add Observations Row for the bills
n_maj = sum(data$maj_election == 1, na.rm = TRUE)
n_prop = sum(data$maj_election == 0, na.rm = TRUE)

obs_row_t2 = data.frame(
  Variable = "Observations",
  Proportional = n_prop,
  Majoritarian = n_maj,
  Difference = ""
)


#Now we do each row one by one for the absenteeism

abs_row_t2 = data.frame(
  Variable = "Absenteeism rate",
  Proportional = mean(absenteeism_perc[maj_election==0],na.rm = TRUE), 
  Majoritarian = mean(absenteeism_perc[maj_election==1],na.rm = TRUE),
  Difference = ""
  )
abs_row_t2$Difference = as.character(round(abs_row_t2$Proportional - abs_row_t2$Majoritarian,3))

abs_row_t2.1 = data.frame(
  Variable = "Observations",
  Proportional = sum(maj_election==0 & !is.na(absenteeism_perc)),
  Majoritarian = sum(maj_election==1 & !is.na(absenteeism_perc)),
  Difference = ""
)
abs_row_t2.2 = data.frame(
  Variable = "Absenteeism rate (first year)",
  Proportional = mean(absenteeism_perc_1[maj_election==0],na.rm = TRUE),
  Majoritarian = mean(absenteeism_perc_1[maj_election==1],na.rm = TRUE),
  Difference = ""
)

abs_row_t2.2$Difference = as.character(round(abs_row_t2.2$Proportional - abs_row_t2.2$Majoritarian,3))

abs_row_t2.3 = data.frame(
  Variable = "Absenteeism rate (last year)",
  Proportional = mean(absenteeism_perc_last[maj_election==0],na.rm = TRUE),
  Majoritarian = mean(absenteeism_perc_last[maj_election==1],na.rm = TRUE),
  Difference = ""
)

abs_row_t2.3$Difference = as.character(round(abs_row_t2.3$Proportional - abs_row_t2.3$Majoritarian,3))

abs_row_t2.4 = data.frame(
  Variable = "Observations",
  Proportional = sum(maj_election==0 & !is.na(absenteeism_perc_1)),
  Majoritarian = sum(maj_election==1 & !is.na(absenteeism_perc_1)),
  Difference = ""
)

#P value for absenteeism
abrp = numeric(length = 3)
abrp[1] = t.test(absenteeism_perc[maj_election==0],absenteeism_perc[maj_election==1])$p.value
abrp[2] = t.test(absenteeism_perc_1[maj_election==0],absenteeism_perc_1[maj_election==1])$p.value
abrp[3] = t.test(absenteeism_perc_last[maj_election==0],absenteeism_perc_last[maj_election==1])$p.value

#Store the stars for absenteeism
abss = character(length = 3)

for (i in 1:3) {
  p_val=abrp[i]
  stars = ""
    if (p_val < 0.01) {
      stars = "***"
    } else if (p_val < 0.05) {
      stars = "**"
    } else if (p_val < 0.1) {
      stars = "*"
    }
  abss[i]=stars
  }

#Add the stars
abs_row_t2$Difference = paste0(abs_row_t2$Difference,abss[1]) 
abs_row_t2.2$Difference = paste0(abs_row_t2.2$Difference,abss[2])
abs_row_t2.3$Difference = paste0(abs_row_t2.3$Difference,abss[3])



# Bind the observation row to the table
table_2.2 = rbind(table_2, obs_row_t2,abs_row_t2,abs_row_t2.1,abs_row_t2.2,abs_row_t2.3,abs_row_t2.4)

# 5. Print with Stargazer
stargazer(table_2.2, type = "text", summary = FALSE, rownames = FALSE,
          title = "Table 2: Bill Sponsorship and Absenteeism Rate by Electoral Rule")




#--------------------------TABLE 3---------------------------------------------

#Panel A

df_panel_a <- d %>% filter(legislature %in% c(12, 13, 14))
df_panel_a <- df_panel_a %>% group_by(uid) %>% mutate(is_switcher = if_else(n_distinct(maj_election) > 1, 1, 0))
df_panel_a <- df_panel_a %>% group_by(uid) %>% mutate(ever_maj = if_else(all(maj_election == 0), 1, 0)) %>%
  ungroup()

#is_switcher is probably never included even tough it is technically in Table 1 
#the reason for this is that it is not included in Table 7, which should replicate pre-treatment characteristics.
#ever_maj is not included here because it changes the results too much compared to the paper. 
ols_modelA_bills <- lm(bills_prop_distr_perc ~ maj_election + male + age + years_school + dif_reg_res + past_appointment_local + 
                         past_pol_national + fresh2 + incumbent_reg_bis + 
                         right5 + past_appointment_parl + clerk + lawyer + director + 
                         pol2 + entrepreneur + teacher + selfemp + physician + factor(legislature), data = df_panel_a)

cluster_vcov <- vcovCL(ols_modelA_bills, cluster = df_panel_a$uid, type = "HC1")
#The HC stands for Heteroskedasticity-Consistent. Heteroskedasticity occurs when the "noise" (error variance) in your data 
#isn't constant across all observations. For example, if high-ranking national leaders have much more variable absenteeism rates 
#than local freshmen.
#HC1 is a specific adjustment formula used to correct this bias
robust_resultsA_bills <- coeftest(ols_modelA_bills, vcov = cluster_vcov)
nobs(ols_modelA_bills)

ols_modelA_abs <- lm(absenteeism_perc ~ maj_election + male + age + years_school + dif_reg_res + past_appointment_local + 
                       past_pol_national + fresh2 + incumbent_reg_bis + 
                       right5 + past_appointment_parl + clerk + lawyer + director + 
                       pol2 + entrepreneur + teacher + selfemp + physician + factor(legislature), data = df_panel_a)

cluster_vcov <- vcovCL(ols_modelA_abs, cluster = df_panel_a$uid, type = "HC1")

robust_resultsA_abs <- coeftest(ols_modelA_abs, vcov = cluster_vcov)
nobs(ols_modelA_abs)

#SETUP FOR PANELS B AND C

d <- d %>%
  mutate(
    maj_numeric = case_when(
      legislature %in% c(12, 13, 14) & maj_election == 1 ~ 1,
      TRUE ~ 0
    )
  )


#PANEL B, without FE==========================================================================================================
# 1. Filter for the relevant terms (X and XI = Old; XII, XIII, XIV = Mixed)
# We need these five terms to compare behavior before and after the 1994 reform.
df_panel_b <- d %>% filter(legislature %in% c(10, 11, 12, 13, 14))

# 2. Fix the "ever_maj" variable for this specific subset
# The paper includes an indicator for whether the politician was never elected 
# in the majoritarian tier.
df_panel_b <- df_panel_b %>% 
  group_by(uid) %>% 
  mutate(never_maj = if_else(any(maj_election == 1), 0, 1)) %>%
  ungroup()

# --- ROW 1: SHARE OF TARGETED BILLS ---
# We use maj_numeric as the DiD estimator 
#maj_numeric = (Treated Group) * (Post Period).
did_modelB_bills <- lm(bills_prop_distr_perc ~ maj_numeric + never_maj +
                         male + age + years_school + dif_reg_res + past_appointment_local + 
                         past_pol_national + fresh2 + incumbent_reg_bis + right5 + 
                         past_appointment_parl + clerk + lawyer + director + pol2 + 
                         entrepreneur + teacher + selfemp + physician + 
                         factor(legislature),
                       data = df_panel_b)

# Clustered standard errors at the individual level (uid) 
vcov_bills <- vcovCL(did_modelB_bills, cluster = df_panel_b$uid, type = "HC1")
results_billsB <- coeftest(did_modelB_bills, vcov = vcov_bills)

nobs(did_modelB_bills)
# --- ROW 2:ABSENTEEISM RATE ---
did_modelB_abs <- lm(absenteeism_perc ~ maj_numeric + never_maj + 
                       male + age + years_school + dif_reg_res + past_appointment_local + 
                       past_pol_national + fresh2 + incumbent_reg_bis + right5 + 
                       past_appointment_parl + clerk + lawyer + director + pol2 + 
                       entrepreneur + teacher + selfemp + physician + 
                       factor(legislature), 
                     data = df_panel_b)

vcov_abs <- vcovCL(did_modelB_abs, cluster = df_panel_b$uid, type = "HC1")
results_absB <- coeftest(did_modelB_abs, vcov = vcov_abs)

nobs(did_modelB_abs)
# PANEL B, With Fixed Effects (FE)==============================================================================================

# Note: We do NOT need "never_maj" here. 
# It is constant for each individual and will be absorbed by the Fixed Effects.

# --- ROW 1: SHARE OF TARGETED BILLS (FE) ---
# We include factor(uid) to create individual fixed effects.
# We ONLY include controls that vary over time (Age, Freshman, Incumbent, etc.)
fe_modelB_bills <- lm(bills_prop_distr_perc ~ maj_numeric + 
                        age + fresh2 + incumbent_reg_bis + right5 + 
                        past_appointment_parl + past_pol_national + dif_reg_res + past_appointment_local +
                        factor(legislature) + factor(uid), 
                      data = df_panel_b)


vcov_bills_fe <- vcovCL(fe_modelB_bills, cluster = df_panel_b$uid, type = "HC1")
robust_results_bills_fe <- coeftest(fe_modelB_bills, vcov = vcov_bills_fe)
print(robust_results_bills_fe[1:5, ])

nobs(fe_modelB_bills)
# --- ROW 2: ABSENTEEISM RATE (FE) ---
fe_modelB_abs <- lm(absenteeism_perc ~ maj_numeric + 
                      age + fresh2 + incumbent_reg_bis + right5 + 
                      past_appointment_parl + past_pol_national + dif_reg_res + past_appointment_local +
                      factor(legislature) + factor(uid), 
                    data = df_panel_b)

vcov_abs_fe <- vcovCL(fe_modelB_abs, cluster = df_panel_b$uid, type = "HC1")
robust_results_abs_fe <- coeftest(fe_modelB_abs, vcov = vcov_abs_fe)
print(robust_results_abs_fe[1:5, ])

nobs(fe_modelB_abs)

#SE too high, try using plm library


# 1. Prepare the Panel Data
# We tell R that 'uid' is the individual ID and 'legislature' is the time variable
pdata <- pdata.frame(df_panel_b, index = c("uid", "legislature"))

# 2. Run the Fixed Effects Model (Within Estimator)
# Note: We REMOVE factor(uid) and factor(legislature) because plm handles them
# We include 'effect = "individual"' for individual FEs
# We include 'factor(legislature)' as a control for Time FEs (Term dummies)
plm_model_billsB <- plm(bills_prop_distr_perc ~ maj_numeric + 
                          age + fresh2 + incumbent_reg_bis + right5 + 
                          past_appointment_parl + past_pol_national + dif_reg_res + past_appointment_local +
                          factor(legislature), 
                        data = pdata, 
                        model = "within", # This means Fixed Effects
                        effect = "individual")

robust_se_plm_billsB <- vcovHC(plm_model_billsB, type = "HC1", cluster = "group")
FEresults_billsB <- coeftest(plm_model_billsB, vcov = robust_se_plm_billsB)

# When calculating the SEs, it uses the correct N - k where k is only the number of variables (about 10), 
#not the number of people. This keeps the multiplier small and your Standard Errors precise.
nobs(plm_model_billsB)

plm_model_absB <- plm(absenteeism_perc ~ maj_numeric + 
                        age + fresh2 + incumbent_reg_bis + right5 + 
                        past_appointment_parl + past_pol_national + dif_reg_res + past_appointment_local + 
                        factor(legislature), 
                      data = pdata, 
                      model = "within", 
                      effect = "individual")

robust_se_plm_absB <- vcovHC(plm_model_absB, type = "HC1", cluster = "group")
FEresults_absB <- coeftest(plm_model_absB, vcov = robust_se_plm_absB)
nobs(plm_model_absB)
#the estimate here is quite different from the paper

#PANEL C, WITHOUT FE==============================================================================================================
df_panel_c <- d %>% filter(legislature %in% c(12, 13, 14, 15))

df_panel_c <- df_panel_c %>% 
  group_by(uid) %>% 
  mutate(never_maj = if_else(any(maj_election == 1), 0, 1)) %>%
  ungroup()

# --- ROW 1: SHARE OF TARGETED BILLS ---
#missing data: had to remove dif_reg_res, past_appointment_local and incumbent_reg_bis

did_modelC_bills <- lm(bills_prop_distr_perc ~ maj_numeric + never_maj + 
                         male + age + years_school +
                         past_pol_national + fresh2 + right5 + 
                         past_appointment_parl + clerk + lawyer + director + pol2 + 
                         entrepreneur + teacher + selfemp + physician + 
                         factor(legislature),
                       data = df_panel_c)

vcov_bills <- vcovCL(did_modelC_bills, cluster = df_panel_c$uid, type = "HC1")
results_billsC <- coeftest(did_modelC_bills, vcov = vcov_bills)
#difference might be due to the fact that past_appointment_local is missing in our data-set but in the paper it is never
#reported as missing in legislature 15, maybe they had access to it on a modified data-set.

nobs(did_modelC_bills)
# --- ROW 2:ABSENTEEISM RATE ---
did_modelC_abs <- lm(absenteeism_perc ~ maj_numeric  + never_maj +
                       male + age + years_school + 
                       past_pol_national + fresh2 + right5 + 
                       past_appointment_parl + clerk + lawyer + director + pol2 + 
                       entrepreneur + teacher + selfemp + physician + 
                       factor(legislature), 
                     data = df_panel_c)

vcov_abs <- vcovCL(did_modelC_abs, cluster = df_panel_c$uid, type = "HC1")
results_absC <- coeftest(did_modelC_abs, vcov = vcov_abs)

nobs(did_modelC_abs)

#PANEL C, WITH FE==============================================================================================================


pdataC <- pdata.frame(df_panel_c, index = c("uid", "legislature"))

plm_model_billsC <- plm(bills_prop_distr_perc ~ maj_numeric + 
                          age + fresh2 + right5 + 
                          past_appointment_parl + past_pol_national + 
                          factor(legislature), 
                        data = pdataC, 
                        model = "within", 
                        effect = "individual")

robust_se_plm_billsC <- vcovHC(plm_model_billsC, type = "HC1", cluster = "group")
FEresults_billsC <- coeftest(plm_model_billsC, vcov = robust_se_plm_billsC)
nobs(plm_model_billsC)


plm_model_absC <- plm(absenteeism_perc ~ maj_numeric + 
                        age + fresh2 + right5 + 
                        past_appointment_parl + past_pol_national + 
                        factor(legislature), 
                      data = pdataC, 
                      model = "within", # This means Fixed Effects
                      effect = "individual")

robust_se_plm_absC <- vcovHC(plm_model_absC, type = "HC1", cluster = "group")
FEresults_absC <- coeftest(plm_model_absC, vcov = robust_se_plm_absC)
nobs(plm_model_absC)

#TABLE 3 CREATION
# PREPARE STANDARD ERRORS
# Stargazer needs the specific column of Robust SEs extracted from your coeftest objects

# Panel A SEs (User only ran OLS for Panel A)
se_A_bills <- robust_resultsA_bills[, "Std. Error"]
se_A_abs   <- robust_resultsA_abs[, "Std. Error"]

# Panel B SEs (OLS and FE)
se_B_bills_ols <- results_billsB[, "Std. Error"]
se_B_bills_fe  <- FEresults_billsB[, "Std. Error"]
se_B_abs_ols   <- results_absB[, "Std. Error"]
se_B_abs_fe    <- FEresults_absB[, "Std. Error"]

# Panel C SEs (OLS and FE)
se_C_bills_ols <- results_billsC[, "Std. Error"]
se_C_bills_fe  <- FEresults_billsC[, "Std. Error"]
se_C_abs_ols   <- results_absC[, "Std. Error"]
se_C_abs_fe    <- FEresults_absC[, "Std. Error"]


# GENERATE TABLES
# We use 'keep' to only show the Treatment Coefficient, hiding the controls


# --- PANEL A: Mixed System (Terms XII-XIV) ---
stargazer(ols_modelA_bills, ols_modelA_abs,
          type = "text",
          title = "Table 3, Panel A: Mixed System (Terms XII-XIV)",
          column.labels = c("Targeted Bills", "Absenteeism"),
          keep = c("maj_election"),
          covariate.labels = c("Effect of majoritarian system"),
          se = list(se_A_bills, se_A_abs),
          digits = 3,
          dep.var.labels.include = FALSE,
          dep.var.caption = "",
          keep.stat = c("n"))

# --- PANEL B: Mixed vs. Proportional Old (Terms X-XIV) ---
stargazer(did_modelB_bills, plm_model_billsB, did_modelB_abs, plm_model_absB,
          type = "text",
          title = "Table 3, Panel B: Mixed vs. Proportional (Terms X-XIV)",
          column.labels = c("Targeted Bills", "Targeted Bills(FE)", "Absenteeism", "Absenteeism(FE)"),
          keep = c("maj_numeric"),
          covariate.labels = c("Effect of majoritarian system"),
          se = list(se_B_bills_ols, se_B_bills_fe, se_B_abs_ols, se_B_abs_fe),
          add.lines = list(c("Individual FE", "No", "Yes", "No", "Yes")),
          digits = 3,
          dep.var.labels.include = FALSE,
          dep.var.caption = "",
          keep.stat = c("n"),
          model.names = FALSE
)

# --- PANEL C: Mixed vs. Proportional New (Terms XII-XV) ---
stargazer(did_modelC_bills, plm_model_billsC, did_modelC_abs, plm_model_absC,
          type = "text",
          title = "Table 3, Panel C: Mixed vs. Proportional (Terms XII-XV)",
          column.labels = c("Targeted Bills", "Targeted Bills(FE)", "Absenteeism", "Absenteeism(FE)"),
          keep = c("maj_numeric"),
          covariate.labels = c("Effect of majoritarian system"),
          se = list(se_C_bills_ols, se_C_bills_fe, se_C_abs_ols, se_C_abs_fe),
          add.lines = list(c("Individual FE", "No", "Yes", "No", "Yes")),
          digits = 3,
          dep.var.labels.include = FALSE,
          dep.var.caption = "",
          keep.stat = c("n"),
          model.names = FALSE)








#--------------------------- Table 4 -----------------------------------------------

#Add to data a new column with the margins of victory
data = data %>% mutate(mv = round(perc_votes - perc_votes_opponent,4))

#Take the MVs and divide them into majoritarian, proportional and all sample
all_mvs = data$mv
maj_mvs = data$mv[data$maj_election == 1]
prop_mvs = data$mv[data$maj_election == 0]

#Create 3 dataframes to store means and observations, one for majoritarian, one for proportional and one for all the sample
all_t4 =data.frame(
  Obs = numeric(length = 6),
  Mean = numeric(length = 6)
)
maj_t4 =data.frame(
  Obs = numeric(length = 6),
  Mean = numeric(length = 6)
)
prop_t4 =data.frame(
  Obs = numeric(length = 6),
  Mean = numeric(length = 6)
)


#Calculate mean and observation of Majoritarian and store them in the dataframe
maj_t4$Obs[1]= length(maj_mvs)
maj_t4$Mean[1] = round(mean(maj_mvs),2)

maj_t4$Obs[2]= length(maj_mvs[maj_mvs<=30 & maj_mvs>=-30])
maj_t4$Mean[2] = round(mean(maj_mvs[maj_mvs<=30 & maj_mvs>=-30],na.rm = TRUE),2)

maj_t4$Obs[3]= length(maj_mvs[maj_mvs<=20 & maj_mvs>=-20])
maj_t4$Mean[3] = round(mean(maj_mvs[maj_mvs<=20 & maj_mvs>=-20],na.rm = TRUE),2)

maj_t4$Obs[4]= length(maj_mvs[maj_mvs<=10 & maj_mvs>=-10])
maj_t4$Mean[4] = round(mean(maj_mvs[maj_mvs<=10 & maj_mvs>=-10],na.rm = TRUE),2)

maj_t4$Obs[5]= length(maj_mvs[maj_mvs<=5 & maj_mvs>=-5])
maj_t4$Mean[5] = round(mean(maj_mvs[maj_mvs<=5 & maj_mvs>=-5],na.rm = TRUE),2)

maj_t4$Obs[6]= length(maj_mvs[maj_mvs<=1 & maj_mvs>=-1])
maj_t4$Mean[6] = round(mean(maj_mvs[maj_mvs<=1 & maj_mvs>=-1],na.rm = TRUE),2)

#Calculate mean and observation of Proportiona and store them in the Proportional dataframe
prop_t4$Obs[1] = sum(!is.na(prop_mvs))
prop_t4$Mean[1] = round(mean(prop_mvs, na.rm = TRUE),2)

prop_t4$Obs[2] = sum(!is.na(prop_mvs[prop_mvs <=30 & prop_mvs >= -30]))
prop_t4$Mean[2] = round(mean(prop_mvs[prop_mvs <=30 & prop_mvs >= -30], na.rm = TRUE),2)

prop_t4$Obs[3] = sum(!is.na(prop_mvs[prop_mvs <=20 & prop_mvs >= -20]))
prop_t4$Mean[3] = round(mean(prop_mvs[prop_mvs <=20 & prop_mvs >= -20], na.rm = TRUE),2)

prop_t4$Obs[4] = sum(!is.na(prop_mvs[prop_mvs <=10 & prop_mvs >= -10]))
prop_t4$Mean[4] = round(mean(prop_mvs[prop_mvs <=10 & prop_mvs >= -10], na.rm = TRUE),2)

prop_t4$Obs[5] = sum(!is.na(prop_mvs[prop_mvs <=5 & prop_mvs >= -5]))
prop_t4$Mean[5] = round(mean(prop_mvs[prop_mvs <=5 & prop_mvs >= -5], na.rm = TRUE),2)

prop_t4$Obs[6] = sum(!is.na(prop_mvs[prop_mvs <=1 & prop_mvs >= -1]))
prop_t4$Mean[6] = round(mean(prop_mvs[prop_mvs <=1 & prop_mvs >= -1], na.rm = TRUE),2)



##Calculate mean and observation of all the sample and store them in the dataframe
all_t4$Obs[1] = sum(!is.na(all_mvs))
all_t4$Mean[1] = round(mean(all_mvs, na.rm = TRUE),2)

all_t4$Obs[2] = sum(!is.na(all_mvs[all_mvs <=30 & all_mvs >= -30]))
all_t4$Mean[2] = round(mean(all_mvs[all_mvs <=30 & all_mvs >= -30], na.rm = TRUE),2)

all_t4$Obs[3] = sum(!is.na(all_mvs[all_mvs <=20 & all_mvs >= -20]))
all_t4$Mean[3] = round(mean(all_mvs[all_mvs <=20 & all_mvs >= -20], na.rm = TRUE),2)

all_t4$Obs[4] = sum(!is.na(all_mvs[all_mvs <=10 & all_mvs >= -10]))
all_t4$Mean[4] = round(mean(all_mvs[all_mvs <=10 & all_mvs >= -10], na.rm = TRUE),2)

all_t4$Obs[5] = sum(!is.na(all_mvs[all_mvs <=5 & all_mvs >= -5]))
all_t4$Mean[5] = round(mean(all_mvs[all_mvs <=5 & all_mvs >= -5], na.rm = TRUE),2)

all_t4$Obs[6] = sum(!is.na(all_mvs[all_mvs <=1 & all_mvs >= -1]))
all_t4$Mean[6] = round(mean(all_mvs[all_mvs <=1 & all_mvs >= -1], na.rm = TRUE),2)


# Combine calculated dataframes into one final dataframe
table_4_final = data.frame(
  Range = c("MV", "MV in [-30, 30]", "MV in [-20, 20]","MV in [-10, 10]", "MV in [-5, 5]","MV in [-1, 1]"),
  Prop_Obs = prop_t4$Obs,
  Prop_Mean = prop_t4$Mean,
  Maj_Obs = maj_t4$Obs,
  Maj_Mean = maj_t4$Mean,
  All_Obs = all_t4$Obs,
  All_Mean = all_t4$Mean
)

print(table_4_final)

#--------------------Table 5-----------------------------------------------------------

#defining all the different intervals needed for Estimation II (also for Table 6)
data = data %>% group_by(uid) %>% mutate(h15 = if_else(mv <= 15 & mv >= -15 , 1, 0))
data = data %>% group_by(uid) %>% mutate(h12 = if_else(mv <= 12 & mv >= -12 , 1, 0))
data = data %>% group_by(uid) %>% mutate(h11 = if_else(mv <= 11 & mv >= -11 , 1, 0))
data = data %>% group_by(uid) %>% mutate(h14 = if_else(mv <= 14 & mv >= -14 , 1, 0))
  

t56 = data %>% filter(!is.na(mv))


#EST 2 WO cov all
rdd1 = lm(bills_prop_distr_perc[h15==1] ~ (maj_election[h15==1] + mv[h15==1])^2,data =t56)
srdd1=coeftest(rdd1, vcov = vcovCL(rdd1, cluster = t56$uid[t56$h15==1]))

#EST2 WO cov first
rdd2 = lm(bills_prop_distr_perc_1[h12==1] ~ (maj_election[h12==1] + mv[h12==1])^2,data =t56)
srdd2=coeftest(rdd2, vcov = vcovCL(rdd2, cluster = t56$uid[t56$h12==1]))

#EST2 WO cov last
rdd3 = lm(bills_prop_distr_perc_last[h15==1] ~ (maj_election[h15==1] + mv[h15==1])^2,data =t56)
srdd3=coeftest(rdd3, vcov = vcovCL(rdd3, cluster = t56$uid[t56$h15==1]))



#EST 2 WITH cov all
r1 = lm(bills_prop_distr_perc[h15==1] ~ (maj_election[h15==1] + mv[h15==1])^2 + male[h15==1] + age[h15==1] + years_school[h15==1] + dif_reg_res[h15==1] + past_appointment_local[h15==1] + 
          past_pol_national[h15==1] + fresh2[h15==1] + incumbent_reg_bis[h15==1] + 
        right5[h15==1] + past_appointment_parl[h15==1] + clerk[h15==1] + lawyer[h15==1] + director[h15==1] + 
          pol2[h15==1] + entrepreneur[h15==1] + teacher[h15==1] + selfemp[h15==1] + physician[h15==1],data =t56)
sr1=coeftest(r1, vcov = vcovCL(r1, cluster = t56$uid[t56$h15==1]))


#EST 2 WITH cov first
r2 = lm(bills_prop_distr_perc_1[h12==1] ~ (maj_election[h12==1] + mv[h12==1])^2 + male[h12==1] + age[h12==1] + years_school[h12==1] + dif_reg_res[h12==1] + past_appointment_local[h12==1] + 
          past_pol_national[h12==1] + fresh2[h12==1] + incumbent_reg_bis[h12==1] + 
          right5[h12==1] + past_appointment_parl[h12==1] + clerk[h12==1] + lawyer[h12==1] + director[h12==1] + 
          pol2[h12==1] + entrepreneur[h12==1] + teacher[h12==1] + selfemp[h12==1] + physician[h12==1],data =t56)
sr2=coeftest(r2, vcov = vcovCL(r2, cluster = t56$uid[t56$h12==1]))

#EST 2 WITH cov last
r3 = lm(bills_prop_distr_perc_last[h15==1] ~ (maj_election[h15==1] + mv[h15==1])^2 + male[h15==1] + age[h15==1] + years_school[h15==1] + dif_reg_res[h15==1] + past_appointment_local[h15==1] + 
          past_pol_national[h15==1] + fresh2[h15==1] + incumbent_reg_bis[h15==1] + 
          right5[h15==1] + past_appointment_parl[h15==1] + clerk[h15==1] + lawyer[h15==1] + director[h15==1] + 
          pol2[h15==1] + entrepreneur[h15==1] + teacher[h15==1] + selfemp[h15==1] + physician[h15==1],data =t56)
sr3=coeftest(r3, vcov = vcovCL(r3, cluster = t56$uid[t56$h15==1]))

#EST 1 WO cov all
rd1 = lm(bills_prop_distr_perc ~ maj_election * (mv + I(mv^2) + I(mv^3)),data =t56)
srd1 = coeftest(rd1, vcov = vcovCL(rd1, cluster = t56$uid))


#EST 1 WO cov first
rd2 = lm(bills_prop_distr_perc_1 ~ maj_election * (mv + I(mv^2) + I(mv^3)),data =t56)
srd2=coeftest(rd2, vcov = vcovCL(rd2, cluster = t56$uid))

#EST 1 WO cov last
rd3 = lm(bills_prop_distr_perc_last ~ maj_election * (mv + I(mv^2) + I(mv^3)),data =t56)
srd3=coeftest(rd3, vcov = vcovCL(rd3, cluster = t56$uid))


#EST 1 WITH cov all

rddd1 = lm(bills_prop_distr_perc ~ maj_election * (mv + I(mv^2) + I(mv^3)) + male + age + years_school + dif_reg_res + past_appointment_local + 
           past_pol_national + fresh2 + incumbent_reg_bis + 
           right5 + past_appointment_parl + clerk + lawyer + director + 
           pol2 + entrepreneur + teacher + selfemp + physician,data =t56)
srddd1=coeftest(rddd1, vcov = vcovCL(rddd1, cluster = t56$uid))


#EST 1 WITH cov first

rddd2 = lm(bills_prop_distr_perc_1 ~ maj_election * (mv + I(mv^2) + I(mv^3)) + male + age + years_school + dif_reg_res + past_appointment_local + 
             past_pol_national + fresh2 + incumbent_reg_bis + 
             right5 + past_appointment_parl + clerk + lawyer + director + 
             pol2 + entrepreneur + teacher + selfemp + physician,data =t56)
srddd2=coeftest(rddd2, vcov = vcovCL(rddd2, cluster = t56$uid))


#EST 1 WITH cov last
rddd3 = lm(bills_prop_distr_perc_last ~ maj_election * (mv + I(mv^2) + I(mv^3)) + male + age + years_school + dif_reg_res + past_appointment_local + 
             past_pol_national + fresh2 + incumbent_reg_bis + 
             right5 + past_appointment_parl + clerk + lawyer + director + 
             pol2 + entrepreneur + teacher + selfemp + physician,data =t56)
srddd3 =coeftest(rddd3, vcov = vcovCL(rddd3, cluster = t56$uid))


table5 = data.frame(
  all_maj_effect = character(length = 6),
  all_treated_obs = numeric(length = 6),
  all_contr_obs = numeric(length = 6),
  mv_maj_effect =character(length = 6),
  mv_treated_obs =numeric(length = 6),
  mv_control_obs = numeric(length = 6)
)
#estimate and standard error of majoritarian in Estimation I
table5$all_maj_effect[1] = paste0(round(rd1$coefficients[2], 3)," (",round(srd1[2, 2], 3),")")
table5$all_maj_effect[2] = paste0(round(rd2$coefficients[2], 3)," (",round(srd2[2, 2], 3),")")
table5$all_maj_effect[3] = paste0(round(rd3$coefficients[2], 3)," (",round(srd3[2, 2], 3),")")
table5$all_maj_effect[4] = paste0(round(rddd1$coefficients[2], 3)," (",round(srddd1[2, 2], 3),")")
table5$all_maj_effect[5] = paste0(round(rddd2$coefficients[2], 3)," (",round(srddd2[2, 2], 3),")")
table5$all_maj_effect[6] = paste0(round(rddd3$coefficients[2], 3)," (",round(srddd3[2, 2], 3),")")

#estimate and standard error of majoritarian in Estimation II
table5$mv_maj_effect[1]= paste0(round(rdd1$coefficients[2], 3)," (",round(srdd1[2, 2], 3),")")
table5$mv_maj_effect[2]= paste0(round(rdd2$coefficients[2], 3)," (",round(srdd2[2, 2], 3),")")
table5$mv_maj_effect[3]= paste0(round(rdd3$coefficients[2], 3)," (",round(srdd3[2, 2], 3),")")
table5$mv_maj_effect[4]= paste0(round(r1$coefficients[2], 3)," (",round(sr1[2, 2], 3),")")
table5$mv_maj_effect[5]= paste0(round(r2$coefficients[2], 3)," (",round(sr2[2, 2], 3),")")
table5$mv_maj_effect[6]= paste0(round(r3$coefficients[2], 3)," (",round(sr3[2, 2], 3),")")

#observations for Estimation I
table5$all_treated_obs[1:6]= sum(t56$maj_election==1)
table5$all_contr_obs[1:6] = sum(t56$maj_election==0)

#observations for Estimation II
table5$mv_treated_obs[1] = sum(t56$maj_election ==1 & t56$h15==1)
table5$mv_treated_obs[2] = sum(t56$maj_election ==1 & t56$h12==1)
table5$mv_treated_obs[3] = sum(t56$maj_election ==1 & t56$h15==1)
table5$mv_treated_obs[4] = table5$mv_treated_obs[1]
table5$mv_treated_obs[5] =table5$mv_treated_obs[2]
table5$mv_treated_obs[6] =table5$mv_treated_obs[3]


table5$mv_control_obs[1] = sum(t56$maj_election==0 & t56$h15==1) 
table5$mv_control_obs[2] = sum(t56$maj_election==0 & t56$h12==1)
table5$mv_control_obs[3] = sum(t56$maj_election==0 & t56$h15==1)
table5$mv_control_obs[4] = table5$mv_control_obs[1]
table5$mv_control_obs[5] = table5$mv_control_obs[2]
table5$mv_control_obs[6] = table5$mv_control_obs[3]


#P-value computation:
#From table 5 we get the estimates and the sd and separate them
all_estimate = as.numeric(sub(" \\(.*", "", table5$all_maj_effect))
all_se = as.numeric(sub(".*\\((.*)\\)", "\\1", table5$all_maj_effect))
mv_estimate = as.numeric(sub(" \\(.*", "", table5$mv_maj_effect))
mv_se = as.numeric(sub(".*\\((.*)\\)", "\\1", table5$mv_maj_effect))

all_p = numeric(length = 6)
mv_p = numeric(length = 6)

for (i in 1:6) {
  all_p[i] =( 1 - pnorm(all_estimate[i] / all_se[i]))*2
  mv_p[i] = (1 - pnorm(mv_estimate[i] / mv_se[i]))*2
  
  stars = ""

    if (all_p[i] < 0.01) {
      stars = "***"
    } else if (all_p[i] < 0.05) {
      stars = "**"
    } else if (all_p[i] < 0.1) {
      stars = "*"
    }
  table5$all_maj_effect[i] = paste0(table5$all_maj_effect[i],stars) 
  
  starsmv = ""
  
  if (mv_p[i] < 0.01) {
    starsmv = "***"
  } else if (mv_p[i] < 0.05) {
    starsmv = "**"
  } else if (mv_p[i] < 0.1) {
    starsmv = "*"
  }
  table5$mv_maj_effect[i] = paste0(table5$mv_maj_effect[i],starsmv)

  }

t5names = rbind("Share of targeted bills without covariates","Share of targeted bills (1st year) without covariates","Share of targeted bills(last year) without covariates",
                "Share of targeted bills with covariates","Share of targeted bills (1st year) with covariates","Share of targeted bills(last year) with covariates")

stargazer(cbind(t5names,table5), type = "text", summary = FALSE, rownames = FALSE,
          title = "Table 5: Bill Sponsorship, RDD Estimates")

#-----------------------------TABLE 6----------------------------------------------------------

#EST 1 WO cov all
rd1_abs = lm(absenteeism_perc ~ maj_election * (mv + I(mv^2) + I(mv^3)),data =t56)
srd1_abs = coeftest(rd1_abs, vcov = vcovCL(rd1_abs, cluster = t56$uid)) #YES

#EST 1 WO cov first
rd2_abs = lm(absenteeism_perc_1 ~ maj_election * (mv + I(mv^2) + I(mv^3)),data =t56)
srd2_abs = coeftest(rd2_abs, vcov = vcovCL(rd2_abs, cluster = t56$uid)) #YES

#EST 1 WO cov last
rd3_abs = lm(absenteeism_perc_last ~ maj_election * (mv + I(mv^2) + I(mv^3)),data =t56)
srd3_abs = coeftest(rd3_abs, vcov = vcovCL(rd3_abs, cluster = t56$uid)) #YES

#EST 1 WITH cov all

rddd1_abs = lm(absenteeism_perc ~ maj_election * (mv + I(mv^2) + I(mv^3)) + male + age + years_school + dif_reg_res + past_appointment_local + 
                 past_pol_national + fresh2 + incumbent_reg_bis + 
                 right5 + past_appointment_parl + clerk + lawyer + director + 
                 pol2 + entrepreneur + teacher + selfemp + physician,data =t56)
srddd1_abs = coeftest(rddd1_abs, vcov = vcovCL(rddd1_abs, cluster = t56$uid))

#EST 1 WITH cov first

rddd2_abs = lm(absenteeism_perc_1 ~ maj_election * (mv + I(mv^2) + I(mv^3)) + male + age + years_school + dif_reg_res + past_appointment_local + 
                 past_pol_national + fresh2 + incumbent_reg_bis +
                 right5 + past_appointment_parl + clerk + lawyer + director + 
                 pol2 + entrepreneur + teacher + selfemp + physician,data =t56)
srddd2_abs = coeftest(rddd2_abs, vcov = vcovCL(rddd2_abs, cluster = t56$uid))

#EST 1 WITH cov last
rddd3_abs = lm(absenteeism_perc_last ~ maj_election * (mv + I(mv^2) + I(mv^3)) + male + age + years_school + dif_reg_res + past_appointment_local + 
                 past_pol_national + fresh2 + incumbent_reg_bis + 
                 right5 + past_appointment_parl + clerk + lawyer + director + 
                 pol2 + entrepreneur + teacher + selfemp + physician,data =t56)
srddd3_abs = coeftest(rddd3_abs, vcov = vcovCL(rddd3_abs, cluster = t56$uid))

#EST 2 WO cov all
rdd1_abs = lm(absenteeism_perc[h14==1] ~ (maj_election[h14==1] + mv[h14==1])^2,data =t56)
srdd1_abs = coeftest(rdd1_abs, vcov = vcovCL(rdd1_abs, cluster = t56$uid[t56$h14==1])) #YES

#EST2 WO cov first
rdd2_abs = lm(absenteeism_perc_1[h11==1] ~ (maj_election[h11==1] + mv[h11==1])^2,data =t56)
srdd2_abs = coeftest(rdd2_abs, vcov = vcovCL(rdd2_abs, cluster = t56$uid[t56$h11==1])) #YES

#EST2 WO cov last
rdd3_abs = lm(absenteeism_perc_last[h15==1] ~ (maj_election[h15==1] + mv[h15==1])^2,data =t56)
srdd3_abs = coeftest(rdd3_abs, vcov = vcovCL(rdd3_abs, cluster = t56$uid[t56$h15==1])) #YES

#EST 2 WITH cov all
r1_abs = lm(absenteeism_perc[h14==1] ~ (maj_election[h14==1] + mv[h14==1])^2 + male[h14==1] + age[h14==1] + years_school[h14==1] + dif_reg_res[h14==1] + past_appointment_local[h14==1] + 
              past_pol_national[h14==1] + fresh2[h14==1] + incumbent_reg_bis[h14==1] + 
              right5[h14==1] + past_appointment_parl[h14==1] + clerk[h14==1] + lawyer[h14==1] + director[h14==1] + 
              pol2[h14==1] + entrepreneur[h14==1] + teacher[h14==1] + selfemp[h14==1] + physician[h14==1],data =t56)
sr1_abs = coeftest(r1_abs, vcov = vcovCL(r1_abs, cluster = t56$uid[t56$h14==1]))


#EST 2 WITH cov first
r2_abs = lm(absenteeism_perc_1[h11==1] ~ (maj_election[h11==1] + mv[h11==1])^2 + male[h11==1] + age[h11==1] + years_school[h11==1] + dif_reg_res[h11==1] + past_appointment_local[h11==1] + 
              past_pol_national[h11==1] + fresh2[h11==1] + incumbent_reg_bis[h11==1] + 
              right5[h11==1] + past_appointment_parl[h11==1] + clerk[h11==1] + lawyer[h11==1] + director[h11==1] + 
              pol2[h11==1] + entrepreneur[h11==1] + teacher[h11==1] + selfemp[h11==1] + physician[h11==1],data =t56)
sr2_abs = coeftest(r2_abs, vcov = vcovCL(r2_abs, cluster = t56$uid[t56$h11==1]))


#EST 2 WITH cov last
r3_abs = lm(absenteeism_perc_last[h15==1] ~ (maj_election[h15==1] + mv[h15==1])^2 + male[h15==1] + age[h15==1] + years_school[h15==1] + dif_reg_res[h15==1] + past_appointment_local[h15==1] + 
              past_pol_national[h15==1] + fresh2[h15==1] + incumbent_reg_bis[h15==1] + 
              right5[h15==1] + past_appointment_parl[h15==1] + clerk[h15==1] + lawyer[h15==1] + director[h15==1] + 
              pol2[h15==1] + entrepreneur[h15==1] + teacher[h15==1] + selfemp[h15==1] + physician[h15==1],data =t56)
sr3_abs = coeftest( r3_abs, vcov = vcovCL(r3_abs, cluster = t56$uid[t56$h15==1]))


table6 = data.frame(
  all_maj_effect = character(length = 6),
  all_treated_obs = numeric(length = 6),
  all_contr_obs = numeric(length = 6),
  mv_maj_effect =character(length = 6),
  mv_treated_obs =numeric(length = 6),
  mv_control_obs = numeric(length = 6)
)

#estimate and standard error of majoritarian in Estimation I
table6$all_maj_effect[1] = paste0(round(rd1_abs$coefficients[2], 3)," (",round(srd1_abs[2, 2], 3),")")
table6$all_maj_effect[2] = paste0(round(rd2_abs$coefficients[2], 3)," (",round(srd2_abs[2, 2], 3),")")
table6$all_maj_effect[3] = paste0(round(rd3_abs$coefficients[2], 3)," (",round(srd3_abs[2, 2], 3),")")
table6$all_maj_effect[4] = paste0(round(rddd1_abs$coefficients[2], 3)," (",round(srddd1_abs[2, 2], 3),")")
table6$all_maj_effect[5] = paste0(round(rddd2_abs$coefficients[2], 3)," (",round(srddd2_abs[2, 2], 3),")")
table6$all_maj_effect[6] = paste0(round(rddd3_abs$coefficients[2], 3)," (",round(srddd3_abs[2, 2], 3),")")

#estimate and standard error of majoritarian in Estimation II
table6$mv_maj_effect[1]= paste0(round(rdd1_abs$coefficients[2], 3)," (",round(srdd1_abs[2, 2], 3),")")
table6$mv_maj_effect[2]= paste0(round(rdd2_abs$coefficients[2], 3)," (",round(srdd2_abs[2, 2], 3),")")
table6$mv_maj_effect[3]= paste0(round(rdd3_abs$coefficients[2], 3)," (",round(srdd3_abs[2, 2], 3),")")
table6$mv_maj_effect[4]= paste0(round(r1_abs$coefficients[2], 3)," (",round(sr1_abs[2, 2], 3),")")
table6$mv_maj_effect[5]= paste0(round(r2_abs$coefficients[2], 3)," (",round(sr2_abs[2, 2], 3),")")
table6$mv_maj_effect[6]= paste0(round(r3_abs$coefficients[2], 3)," (",round(sr3_abs[2, 2], 3),")")


#observations for Estimation I
table6$all_treated_obs[1]= sum(t56$maj_election==1 & !is.na(t56$absenteeism_perc))
table6$all_treated_obs[2]= sum(t56$maj_election==1 & !is.na(t56$absenteeism_perc_1))
table6$all_treated_obs[3]= sum(t56$maj_election==1 & !is.na(t56$absenteeism_perc_last))
table6$all_treated_obs[4] = table6$all_treated_obs[1]
table6$all_treated_obs[5] = table6$all_treated_obs[2]
table6$all_treated_obs[6] = table6$all_treated_obs[3]

table6$all_contr_obs[1] = sum(t56$maj_election==0 & !is.na(t56$absenteeism_perc))
table6$all_contr_obs[2] = sum(t56$maj_election==0 & !is.na(t56$absenteeism_perc_1))
table6$all_contr_obs[3] = sum(t56$maj_election==0 & !is.na(t56$absenteeism_perc_last))
table6$all_contr_obs[4] = table6$all_contr_obs[1]
table6$all_contr_obs[5] =table6$all_contr_obs[2]
table6$all_contr_obs[6] = table6$all_contr_obs[3]

#observations for Estimation II
table6$mv_treated_obs[1] = sum(t56$maj_election ==1 & t56$h14==1 & !is.na(t56$absenteeism_perc))
table6$mv_treated_obs[2] = sum(t56$maj_election ==1 & t56$h11==1 & !is.na(t56$absenteeism_perc_1))
table6$mv_treated_obs[3] = sum(t56$maj_election ==1 & t56$h15==1 & !is.na(t56$absenteeism_perc_last))
table6$mv_treated_obs[4] = table6$mv_treated_obs[1]
table6$mv_treated_obs[5] =table6$mv_treated_obs[2]
table6$mv_treated_obs[6] =table6$mv_treated_obs[3]


table6$mv_control_obs[1] = sum(t56$maj_election==0 & t56$h14==1 & !is.na(t56$absenteeism_perc)) 
table6$mv_control_obs[2] = sum(t56$maj_election==0 & t56$h11==1 & !is.na(t56$absenteeism_perc_1))
table6$mv_control_obs[3] = sum(t56$maj_election==0 & t56$h15==1& !is.na(t56$absenteeism_perc_last))
table6$mv_control_obs[4] = table6$mv_control_obs[1]
table6$mv_control_obs[5] = table6$mv_control_obs[2]
table6$mv_control_obs[6] = table6$mv_control_obs[3]

#P-value estimation
#From table 6 we get the estimates and the sd and separate them
all_estimate6 = as.numeric(sub(" \\(.*", "", table6$all_maj_effect))
all_se6 = as.numeric(sub(".*\\((.*)\\)", "\\1", table6$all_maj_effect))
mv_estimate6 = as.numeric(sub(" \\(.*", "", table6$mv_maj_effect))
mv_se6 = as.numeric(sub(".*\\((.*)\\)", "\\1", table6$mv_maj_effect))

all_p6 = numeric(length = 6)
mv_p6 = numeric(length = 6)


for (i in 1:6) {
  all_p6[i] =(pnorm(all_estimate6[i] / all_se6[i]))*2
  mv_p6[i] = (pnorm(mv_estimate6[i] / mv_se6[i]))*2
  
  stars = ""
 
  if (all_p6[i] < 0.01) {
    stars = "***"
  } else if (all_p6[i] < 0.05) {
    stars = "**"
  } else if (all_p6[i] < 0.1) {
    stars = "*"
  }
  
  table6$all_maj_effect[i] = paste0(table6$all_maj_effect[i],stars) 
  
  starsmv = ""
  
  if (mv_p6[i] < 0.01) {
    starsmv = "***"
  } else if (mv_p6[i] < 0.05) {
    starsmv = "**"
  } else if (mv_p6[i] < 0.1) {
    starsmv = "*"
  }
  table6$mv_maj_effect[i] = paste0(table6$mv_maj_effect[i],starsmv)
  
}

t6names = rbind("Absenteeism rate without covariates","Absenteeism rate (first year) without covariates","Absenteeism rate (last year) without covariates",
                "Absenteeism rate (first year) with covariates","Absenteeism rate (first year) with covariates","Absenteeism rate (last year) with covariates")

stargazer(cbind(t6names,table6), type = "text", summary = FALSE, rownames = FALSE,
          title = "Table 6: Absenteeism Rate, RDD Estimates")

#-------------------------------------Figure 1 -------------------------------------

# -----data# ---------------Im1------------------------------------------
plot_data = subset(data, mv >= -50 & mv <= 50)


# Calculate prediction lines with clustered standard errors

#Create a smooth grid for plotting lines
grid_data = data.frame(mv = seq(-50, 50, by = 0.5))
grid_data$maj_election = as.numeric(grid_data$mv > 0)


# Create the model matrix for the grid
X_matrix = model.matrix(~ maj_election * (mv + I(mv^2) + I(mv^3)), data = grid_data)

#Get the variance-covariance matrix clustered by politician_id
vrd1 = vcovCL(rd1, cluster = t56$uid, type = "HC1")

# Calculate standard errors for every point
pred_se = sqrt(diag(X_matrix %*% vrd1 %*% t(X_matrix)))

#Calculate Fits and Intervals (95%)
grid_data$fit = as.numeric(X_matrix %*% coef(rd1))
grid_data$lwr = grid_data$fit - (1.96 * pred_se)
grid_data$upr = grid_data$fit + (1.96 * pred_se)

# Extract "real data" points using rdplot (no plotting)
# hide = TRUE prevents it from plotting anything.
rd_obj = rdplot(y = plot_data$bills_prop_distr_perc,x = plot_data$mv,c = 0,nbins = 10,x.lim = c(-50, 50),hide = TRUE)

# Extract the binned data frame from the result object
points_data = rd_obj$vars_bins

#Build the final plot (points + clustered CI lines)
im1 = ggplot() +
  #Add the "real data" points (from rdplot bins)
  geom_point(data = points_data,aes(x = rdplot_mean_x, y = rdplot_mean_y), shape = 1) +
  
  # Add central fit line (split at 0)
  geom_line(data = grid_data, aes(x = mv, y = fit, group = maj_election), color = "black", size = 1) +
  
  # Add clustered Confidence Intervals 
  geom_line(data = grid_data, aes(x = mv, y = lwr, group = maj_election),linetype = "dashed", color = "black") +
  geom_line(data = grid_data, aes(x = mv, y = upr, group = maj_election),linetype = "dashed", color = "black") +
  
  # Formatting
  geom_vline(xintercept = 0, color = "black") +
  coord_cartesian(xlim = c(-50, 50), ylim = c(-0.05, 0.2)) +
  labs(x = "Margin of Victory", y = "Bills_prop_distr_perc") +
  theme_classic()

#---------------------Im2-------------------------------------
vrd2 = vcovCL(rd2, cluster = t56$uid, type = "HC1")
pred_se = sqrt(diag(X_matrix %*% vrd2 %*% t(X_matrix)))
grid_data$fit = as.numeric(X_matrix %*% coef(rd2))
grid_data$lwr = grid_data$fit - (1.96 * pred_se)
grid_data$upr = grid_data$fit + (1.96 * pred_se)
rd_obj = rdplot(y = plot_data$bills_prop_distr_perc_1,x = plot_data$mv,c = 0,nbins = 10,x.lim = c(-50, 50),hide = TRUE)
points_data = rd_obj$vars_bins
im2 =ggplot() +
  geom_point(data = points_data,aes(x = rdplot_mean_x, y = rdplot_mean_y), shape = 1) +
  geom_line(data = grid_data, aes(x = mv, y = fit, group = maj_election), color = "black", size = 1) +
  geom_line(data = grid_data, aes(x = mv, y = lwr, group = maj_election),linetype = "dashed", color = "black") +
  geom_line(data = grid_data, aes(x = mv, y = upr, group = maj_election),linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, color = "black") +
  coord_cartesian(xlim = c(-50, 50), ylim = c(-0.05, 0.2)) +
  labs(x = "Margin of Victory", y = "Bills_prop_distr_perc_1") +
  theme_classic()
#----------------------Im3----------------------------------------
vrd3 = vcovCL(rd3, cluster = t56$uid, type = "HC1")
pred_se = sqrt(diag(X_matrix %*% vrd3 %*% t(X_matrix)))
grid_data$fit = as.numeric(X_matrix %*% coef(rd3))
grid_data$lwr = grid_data$fit - (1.96 * pred_se)
grid_data$upr = grid_data$fit + (1.96 * pred_se)
rd_obj = rdplot(y = plot_data$bills_prop_distr_perc_last,x = plot_data$mv,c = 0,nbins = 10,x.lim = c(-50, 50),hide = TRUE)
points_data = rd_obj$vars_bins
im3 = ggplot() +
  geom_point(data = points_data,aes(x = rdplot_mean_x, y = rdplot_mean_y), shape = 1) +
  geom_line(data = grid_data, aes(x = mv, y = fit, group = maj_election), color = "black", size = 1) +
  geom_line(data = grid_data, aes(x = mv, y = lwr, group = maj_election),linetype = "dashed", color = "black") +
  geom_line(data = grid_data, aes(x = mv, y = upr, group = maj_election),linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, color = "black") +
  coord_cartesian(xlim = c(-50, 50), ylim = c(-0.05, 0.2)) +
  labs(x = "Margin of Victory", y = "Bills_prop_distr_perc_last") +
  theme_classic()
#-----------------Im4---------------------------------------
vrd1_abs = vcovCL(rd1_abs, cluster = t56$uid, type = "HC1")
pred_se = sqrt(diag(X_matrix %*% vrd1_abs %*% t(X_matrix)))
grid_data$fit = as.numeric(X_matrix %*% coef(rd1_abs))
grid_data$lwr = grid_data$fit - (1.96 * pred_se)
grid_data$upr = grid_data$fit + (1.96 * pred_se)
rd_obj = rdplot(y = plot_data$absenteeism_perc,x = plot_data$mv,c = 0,nbins = 10,x.lim = c(-50, 50),hide = TRUE)
points_data = rd_obj$vars_bins
im4 =ggplot() +
  geom_point(data = points_data,aes(x = rdplot_mean_x, y = rdplot_mean_y), shape = 1) +
  geom_line(data = grid_data, aes(x = mv, y = fit, group = maj_election), color = "black", size = 1) +
  geom_line(data = grid_data, aes(x = mv, y = lwr, group = maj_election),linetype = "dashed", color = "black") +
  geom_line(data = grid_data, aes(x = mv, y = upr, group = maj_election),linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, color = "black") +
  coord_cartesian(xlim = c(-50, 50), ylim = c(-0.2, 1)) +
  labs(x = "Margin of Victory", y = "Absenteeism_perc") +
  theme_classic()
#-----------------------Im5 -----------------------
vrd2_abs = vcovCL(rd2_abs, cluster = t56$uid, type = "HC1")
pred_se = sqrt(diag(X_matrix %*% vrd2_abs %*% t(X_matrix)))
grid_data$fit = as.numeric(X_matrix %*% coef(rd2_abs))
grid_data$lwr = grid_data$fit - (1.96 * pred_se)
grid_data$upr = grid_data$fit + (1.96 * pred_se)
rd_obj = rdplot(y = plot_data$absenteeism_perc_1,x = plot_data$mv,c = 0,nbins = 10,x.lim = c(-50, 50),hide = TRUE)
points_data = rd_obj$vars_bins
im5=ggplot() +
  geom_point(data = points_data,aes(x = rdplot_mean_x, y = rdplot_mean_y), shape = 1) +
  geom_line(data = grid_data, aes(x = mv, y = fit, group = maj_election), color = "black", size = 1) +
  geom_line(data = grid_data, aes(x = mv, y = lwr, group = maj_election),linetype = "dashed", color = "black") +
  geom_line(data = grid_data, aes(x = mv, y = upr, group = maj_election),linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, color = "black") +
  coord_cartesian(xlim = c(-50, 50), ylim = c(-0.2, 2)) +
  labs(x = "Margin of Victory", y = "Absenteeism_perc_1") +
  theme_classic()
#----------------Im6-------------------
vrd3_abs = vcovCL(rd3_abs, cluster = t56$uid, type = "HC1")
pred_se = sqrt(diag(X_matrix %*% vrd3_abs %*% t(X_matrix)))
grid_data$fit = as.numeric(X_matrix %*% coef(rd3_abs))
grid_data$lwr = grid_data$fit - (1.96 * pred_se)
grid_data$upr = grid_data$fit + (1.96 * pred_se)
rd_obj = rdplot(y = plot_data$absenteeism_perc_last,x = plot_data$mv,c = 0,nbins = 10,x.lim = c(-50, 50),hide = TRUE)
points_data = rd_obj$vars_bins
im6=ggplot() +
  geom_point(data = points_data,aes(x = rdplot_mean_x, y = rdplot_mean_y),  shape = 1) +
  geom_line(data = grid_data, aes(x = mv, y = fit, group = maj_election), color = "black", size = 1) +
  geom_line(data = grid_data, aes(x = mv, y = lwr, group = maj_election),linetype = "dashed", color = "black") +
  geom_line(data = grid_data, aes(x = mv, y = upr, group = maj_election),linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, color = "black") +
  coord_cartesian(xlim = c(-50, 50), ylim = c(-0.2, 2)) +
  labs(x = "Margin of Victory", y = "Absenteeism_perc_last") +
  theme_classic()

#Plot everything
grid.arrange(im1,im2,im3,im4,im5,im6, nrow = 2, ncol = 3)


#---------------------Table 7--------------------------------------

vars = c("male", "age", "years_school", "dif_reg_res", "past_appointment_local", 
          "past_pol_national", "fresh2", "incumbent_reg_bis", "right5", 
          "past_appointment_parl", "clerk", "lawyer", "director", "pol2", 
          "entrepreneur", "teacher", "selfemp", "physician")


t7e1 = character(length = length(vars)) 
t7e2 = character(length = length(vars)) 
t71t = numeric(length = length(vars))
t72t = numeric(length = length(vars))
t71c = numeric(length = length(vars))
t72c =numeric(length = length(vars))

#number of observations for treatmen and control sample I
t71t[1:18] = sum(t56$maj_election ==1)
t71c[1:18]= sum(t56$maj_election ==0)
#number of observations for treatmen and control sample II
t72t[1:18] = sum(t56$maj_election ==1 & !is.na(t56$absenteeism_perc))
t72c[1:18] = sum(t56$maj_election ==0 & !is.na(t56$absenteeism_perc))


for (i in 1:length(vars)) {
  var_name = vars[i]
  f = as.formula(paste(var_name, "~ maj_election * (mv + I(mv^2) + I(mv^3))"))
  est = lm(f, data = data)
  sd = coeftest(est, vcov = vcovCL(est, cluster = data$uid))
  
  
  f2 = as.formula(paste(var_name, "~ maj_election * (mv + I(mv^2) + I(mv^3))"))
  est2 = lm(f2, data = t56[!is.na(t56$absenteeism_perc), ])
  sd2 = coeftest(est2, vcov = vcovCL(est2, cluster = t56$uid[!is.na(t56$absenteeism_perc) ]))
  
  stars = ""
  pval = sd[2, 4] 
  if (pval < 0.01) {
    stars = "***"
  } else if (pval < 0.05) {
    stars = "**"
  } else if (pval < 0.1) {
    stars = "*"
  }
  coef_est = round(sd[2, 1], 3)
  coef_se  = round(sd[2, 2], 3) 
  t7e1[i] = paste0(coef_est, " [", coef_se, "]", stars)
  
  stars2 = ""
  pval2 = sd2[2, 4] 
  if (pval2 < 0.01) {
    stars2 = "***"
  } else if (pval2 < 0.05) {
    stars2 = "**"
  } else if (pval2 < 0.1) {
    stars2 = "*"
  }
  coef_est2 = round(sd2[2, 1], 3) 
  coef_se2  = round(sd2[2, 2], 3) 
  t7e2[i] = paste0(coef_est2, " [", coef_se2, "]", stars2)
}

t7names =rbind("Male","Age","Years of schooling","Different residence","Local government experience","National politician","Freshman","Incumbent","Center-right","Parliament appointment","Clerk","Lawyer", "Executive","Politician","Entrepreneur","Teacher","Self employed","Physician")

table7_df = data.frame(
  "Variable" = t7names,
  "Jump (RDD-I)" = t7e1,
  "Treated (I)" = t71t,
  "Control (I)" = t71c,
  "Jump (RDD-II)" = t7e2,
  "Treated (II)" = t72t,
  "Control (II)" = t72c,
  "check.names" = FALSE
)

stargazer(table7_df,type = "text",summary = FALSE,rownames = FALSE, title = "Table 7: Balance Tests of Pretreatment Characteristics")


#---------------------Table 8----------------------------------

future_status <- d %>%
  filter(legislature %in% c(12, 13, 14)) %>%
  mutate(mv = perc_votes - perc_votes_opponent) %>%
  # CLEANING: Remove observations where MV is missing
  filter(!is.na(mv)) %>%
  # SELECT relevant columns. We keep 'legislature' to distinguish the events.
  transmute(uid, future_leg = legislature, future_maj = maj_election, future_mv = mv)

#PREPARE PAST DATA (Terms 10 and 11)
past_data <- d %>%
  filter(legislature %in% c(10, 11)) %>%
  select(uid, past_leg = legislature, bills_prop_distr_perc, absenteeism_perc)

#MERGE
# This is a many-to-many join. 
# Example: If Politician A is in Term 10 (Past) and ran in Terms 12 & 13 (Future),
# this will create 2 rows for that politician (Term 10 paired with Term 12, Term 10 paired with Term 13).
falsification_df <- inner_join(past_data, future_status, by = "uid")

#PREPARE AVERAGED DATA FOR COMBINED X and XI
# We calculate the mean outcome for each politician across Terms 10 and 11.
past_avg <- past_data %>%
  group_by(uid) %>%
  summarise(
    bills_prop_distr_perc = mean(bills_prop_distr_perc, na.rm = TRUE),
    absenteeism_perc      = mean(absenteeism_perc, na.rm = TRUE)
  )

# Merge the AVERAGED past data with the future status
falsification_avg_df <- inner_join(past_avg, future_status, by = "uid")

# Create Subsets for Bills
bills_X   <- falsification_df %>% filter(past_leg == 10, !is.na(bills_prop_distr_perc))
bills_XI  <- falsification_df %>% filter(past_leg == 11, !is.na(bills_prop_distr_perc))
bills_XXI <- falsification_avg_df %>% filter(!is.na(bills_prop_distr_perc))
# Create Subsets for Absenteeism
abs_X     <- falsification_df %>% filter(past_leg == 10, !is.na(absenteeism_perc))
abs_XI    <- falsification_df %>% filter(past_leg == 11, !is.na(absenteeism_perc))
abs_XXI   <- falsification_avg_df %>% filter(!is.na(absenteeism_perc))

#RUN REGRESSIONS
# 1. BILLS (Term X)
model_1 <- lm(bills_prop_distr_perc ~ future_maj * (future_mv + I(future_mv^2) + I(future_mv^3)), 
              data = bills_X)
# CLUSTER SEs by UID
test_1 <- coeftest(model_1, vcov = vcovCL(model_1, cluster = bills_X$uid))

#  2. BILLS (Term XI) 
model_2 <- lm(bills_prop_distr_perc ~ future_maj * (future_mv + I(future_mv^2) + I(future_mv^3)), 
              data = bills_XI)
test_2 <- coeftest(model_2, vcov = vcovCL(model_2, cluster = bills_XI$uid))

#  3. BILLS (Terms X + XI) 
model_3 <- lm(bills_prop_distr_perc ~ future_maj * (future_mv + I(future_mv^2) + I(future_mv^3)), 
              data = bills_XXI)
test_3 <- coeftest(model_3, vcov = vcovCL(model_3, cluster = bills_XXI$uid))

#  4. ABSENTEEISM (Term X) 
model_4 <- lm(absenteeism_perc ~ future_maj * (future_mv + I(future_mv^2) + I(future_mv^3)), 
              data = abs_X)
test_4 <- coeftest(model_4, vcov = vcovCL(model_4, cluster = abs_X$uid))

#  5. ABSENTEEISM (Term XI) 
model_5 <- lm(absenteeism_perc ~ future_maj * (future_mv + I(future_mv^2) + I(future_mv^3)), 
              data = abs_XI)
test_5 <- coeftest(model_5, vcov = vcovCL(model_5, cluster = abs_XI$uid))

#  6. ABSENTEEISM (Terms X + XI) 
model_6 <- lm(absenteeism_perc ~ future_maj * (future_mv + I(future_mv^2) + I(future_mv^3)), 
              data = abs_XXI)
test_6 <- coeftest(model_6, vcov = vcovCL(model_6, cluster = abs_XXI$uid))

#TABLE CREATION

# Model 1: Bills (X)
c1 <- test_1["future_maj", "Estimate"]
s1 <- test_1["future_maj", "Std. Error"]
p1 <- test_1["future_maj", "Pr(>|t|)"]

# Model 2: Bills (XI)
c2 <- test_2["future_maj", "Estimate"]
s2 <- test_2["future_maj", "Std. Error"]
p2 <- test_2["future_maj", "Pr(>|t|)"]

# Model 3: Bills (X-XI)
c3 <- test_3["future_maj", "Estimate"]
s3 <- test_3["future_maj", "Std. Error"]
p3 <- test_3["future_maj", "Pr(>|t|)"]

# Model 4: Absenteeism (X)
c4 <- test_4["future_maj", "Estimate"]
s4 <- test_4["future_maj", "Std. Error"]
p4 <- test_4["future_maj", "Pr(>|t|)"]

# Model 5: Absenteeism (XI)
c5 <- test_5["future_maj", "Estimate"]
s5 <- test_5["future_maj", "Std. Error"]
p5 <- test_5["future_maj", "Pr(>|t|)"]

# Model 6: Absenteeism (X-XI)
c6 <- test_6["future_maj", "Estimate"]
s6 <- test_6["future_maj", "Std. Error"]
p6 <- test_6["future_maj", "Pr(>|t|)"]

# Extract OBSERVATION COUNTS manually 

# Bills (X)
n_tr_1 <- sum(bills_X$future_maj == 1, na.rm = TRUE)
n_ct_1 <- sum(bills_X$future_maj == 0, na.rm = TRUE)

# Bills (XI)
n_tr_2 <- sum(bills_XI$future_maj == 1, na.rm = TRUE)
n_ct_2 <- sum(bills_XI$future_maj == 0, na.rm = TRUE)

# Bills (X-XI)
n_tr_3 <- sum(bills_XXI$future_maj == 1, na.rm = TRUE)
n_ct_3 <- sum(bills_XXI$future_maj == 0, na.rm = TRUE)

# Absenteeism (X)
n_tr_4 <- sum(abs_X$future_maj == 1, na.rm = TRUE)
n_ct_4 <- sum(abs_X$future_maj == 0, na.rm = TRUE)

# Absenteeism (XI)
n_tr_5 <- sum(abs_XI$future_maj == 1, na.rm = TRUE)
n_ct_5 <- sum(abs_XI$future_maj == 0, na.rm = TRUE)

# Absenteeism (X-XI)
n_tr_6 <- sum(abs_XXI$future_maj == 1, na.rm = TRUE)
n_ct_6 <- sum(abs_XXI$future_maj == 0, na.rm = TRUE)

# Format the "Effect" column (Combine Coef, Stars, and SE) 

# Helper logic to add stars based on p-value (Standard: ***<0.01, **<0.05, *<0.1)
add_stars <- function(est, p) {
  if (p < 0.01) { paste0(round(est, 3), "***") }
  else if (p < 0.05) { paste0(round(est, 3), "**") }
  else if (p < 0.10) { paste0(round(est, 3), "*") }
  else { paste0(round(est, 3)) }
}

# Create formatted strings: "0.028** (0.012)"
# Note: Table 8 puts SEs in brackets. We'll format as "Coeff (SE)" for the table row.
row_1_est <- paste0(add_stars(c1, p1), " (", round(s1, 3), ")")
row_2_est <- paste0(add_stars(c2, p2), " (", round(s2, 3), ")")
row_3_est <- paste0(add_stars(c3, p3), " (", round(s3, 3), ")")
row_4_est <- paste0(add_stars(c4, p4), " (", round(s4, 3), ")")
row_5_est <- paste0(add_stars(c5, p5), " (", round(s5, 3), ")")
row_6_est <- paste0(add_stars(c6, p6), " (", round(s6, 3), ")")

#Construct the Data Frame 

table_data <- data.frame(
  "Dependent Variable" = c(
    "Share of targeted bills X",
    "Share of targeted bills XI",
    "Share of targeted bills X-XI",
    "Absenteeism rate X",
    "Absenteeism rate XI",
    "Absenteeism rate X-XI"
  ),
  "Effect of majoritarian system" = c(
    row_1_est, row_2_est, row_3_est, 
    row_4_est, row_5_est, row_6_est
  ),
  "No. of treated obs." = c(n_tr_1, n_tr_2, n_tr_3, n_tr_4, n_tr_5, n_tr_6),
  "No. of control obs." = c(n_ct_1, n_ct_2, n_ct_3, n_ct_4, n_ct_5, n_ct_6)
)


stargazer(
  table_data,
  type = "text",             # Change to "latex" or "html" as needed
  summary = FALSE,           # Tells stargazer to print the dataframe as-is
  rownames = FALSE,          # Hide row numbers
  title = "TABLE 8 - FALSIFICATION TESTS",
  align = TRUE
)





