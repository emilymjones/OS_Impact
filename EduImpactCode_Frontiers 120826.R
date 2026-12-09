## Title: Education impact analysis
## Date: 021826
## Author: Emily Jones

# set up
library(readxl)
library(epiR)
library(pROC)
library(tidyr)
library(tidyverse)
library(dplyr)
library(knitr)
library(MASS)
library(pscl)
library(broom)
library(broom.mixed)
library(lmtest)
library(kableExtra)
library(emmeans)
library(gt)
library(gtsummary)
setwd("C://Users//EmilyJones//OneDrive - Operation Smile Inc//Manuscripts//education impact")

# import data
eduimp <- read_excel("C://Users//EmilyJones//OneDrive - Operation Smile Inc//Manuscripts//education impact//impact manuscript data 021726.xlsx")


########################### Clean data ########################################################

#add row ID to track cleaning/exclusion
eduimp <- eduimp %>%
  mutate(row_id = row_number())


#filter biomeds and physiologists out
eduimp <- eduimp %>% filter(specialty != 12) #987 --> 955
eduimp <- eduimp %>% filter(specialty != 13) #955 --> 955


#regroup specialty and country variable
eduimp <- eduimp %>%
  mutate(
    # recode specialty
    specialty_grp = case_when(
      specialty %in% c(1, 2)       ~ "Operative",
      specialty %in% c(5, 6, 7)    ~ "Nurses",
      specialty %in% c(8, 9, 10, 11) ~ "Auxiliary Care",
      specialty %in% c(3, 4)       ~ "Pre/post Operative",
      TRUE ~ NA_character_
    ),
    specialty_grp = as.factor(specialty_grp), #treats as catvar
# recode country
country_grp = case_when(
  country %in% c(5,20,24,28,29,31,33,35,36,40,42,210,49,57,58,60,61,
                 67,68,71,75,76,97,106,107,113,114,117,120,121,128,131,
                 137,138,158,165,167,169,170,175,176,180,187,189,196,208,209) ~ "SSA",
  country %in% c(3,14,45,55,86,87,89,94,100,105,108,127,142,0,154,166, #MENA
                 179,184,192,193,198,207,
                 1,8,11,15,21,26,32,38,53,69,84,85,93,96,101,103,115, #Asia
                 116,125,129,133,144,150,185,186,188,202,206,212,214) ~ "MENA + Asia",
  # country %in% c(1,8,11,15,21,26,32,38,53,69,84,85,93,96,101,103,115,
  #                116,125,129,133,144,150,185,186,188,202,206,212,214) ~ "Asia", #only 5 responses, 4 from vietnam and 1 from phl
  country %in% c(6,7,13,16,19,22,25,37,39,41,44,50,51,54,56,73,74,77,
                 79,80,92,122,136,146,148,149,160,161,162,181,191,201,205) ~ "LAC",
  # country %in% c(2,4,9,10,17,18,23,27,34,43,46,48,59,63,64,65,70,72,81,
  #                83,88,90,98,99,104,109,110,111,118,119,123,124,126,132,
  #                134,135,139,140,145,147,151,152,156,157,163,164,168,171,
  #                172,173,174,177,182,183,190,194,195,197,199,200,203,204) ~ "Other",
  TRUE ~ NA_character_
),
country_grp = as.factor(country_grp) #treats as catvar
) %>%
  filter(!is.na(country_grp)) #remove other from data set
## 955 --> 935



#### create dataset with no missingness

#filter out empty training status
eduimp_complete <- eduimp %>% filter(!is.na(training_status)) # 935 --> 928

#filter out empty cleft patients and benefit
eduimp_complete <- eduimp %>% filter(!is.na(cleft_patients)) 
eduimp_complete <- eduimp %>% filter(!is.na(cleft_benefit)) # 928 --> 704

    
    

#set cleft impact to numeric
eduimp_complete <- eduimp_complete %>%
  mutate(cleft_impact = as.numeric(cleft_impact))

# verify recoding
table(eduimp_complete$specialty_grp) 
table(eduimp_complete$country_grp)

# check for any NAs introduced by unmatched codes
sum(is.na(eduimp_complete$specialty_grp)) #zero
sum(is.na(eduimp_complete$country_grp)) #zero
sum(is.na(eduimp_complete$training_status)) #zero

################################## sensitivity analysis: completed vs excluded records #######################

# records excluded from the analytic (complete) sample during cleaning/missingness steps
eduimp_excluded <- eduimp %>%
  filter(!(row_id %in% eduimp_complete$row_id))

# quick check of Ns
nrow(eduimp_complete)  # analytic sample
nrow(eduimp_excluded)  # excluded sample
nrow(eduimp_complete) + nrow(eduimp_excluded) == nrow(eduimp)  # should be TRUE

# label each dataset before combining
eduimp_complete_sens <- eduimp_complete %>%
  mutate(
    training_status = factor(
      training_status,
      levels = c(1, 2, "In-training", "Fully qualified"),
      labels = c("In-training", "Fully qualified", "In-training", "Fully qualified")
    ),
    sens_group = "Included (Analytic Sample)"
  )

eduimp_excluded_sens <- eduimp_excluded %>%
  mutate(
    training_status = factor(
      training_status,
      levels = c(1, 2, "In-training", "Fully qualified"),
      labels = c("In-training", "Fully qualified", "In-training", "Fully qualified")
    ),
    sens_group = "Excluded (Missing Data)"
  )

# match training_status labeling between the two datasets before combining
eduimp_excluded_sens <- eduimp_excluded_sens %>%
  mutate(
    training_status = factor(
      training_status,
      levels = c(1, 2),
      labels = c("In-training", "Fully qualified")
    )
  )

# combine into one dataset for comparison
sens_vars <- c("country_grp", "specialty_grp", "training_status",
               "previous_programs", "training_remaining", "practicing_years")

eduimp_sensitivity <- bind_rows(
  eduimp_complete_sens %>% dplyr::select(all_of(sens_vars), sens_group),
  eduimp_excluded_sens %>% dplyr::select(all_of(sens_vars), sens_group)
) %>%
  mutate(sens_group = factor(sens_group,
                             levels = c("Included (Analytic Sample)", "Excluded (Missing Data)")))

### sensitivity table

eduimp.senstab <- eduimp_sensitivity %>%
  tbl_summary(
    by = sens_group,
    type = list(
      training_remaining ~ "continuous",
      practicing_years   ~ "continuous",
      previous_programs  ~ "continuous"
    ),
    statistic = list(
      all_continuous()  ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      country_grp        ~ "Region",
      specialty_grp      ~ "Specialty",
      training_status    ~ "Training status",
      previous_programs  ~ "Previous OS programs",
      training_remaining ~ "Training remaining (years)",
      practicing_years   ~ "Time in practice (years)"
    ),
    missing = "no"
  ) %>%
  add_overall(last = TRUE) %>%
  add_p(
    test = list(
      all_categorical() ~ "chisq.test",
      all_continuous()  ~ "wilcox.test"     # non-normal
    )
  ) %>%
  bold_labels() %>%
  modify_table_styling(
    columns = everything(),
    footnote = NA
  )

gt_senstab <- eduimp.senstab %>%
  as_gt() %>%
  tab_header(
    title = "Supplemental Table. Sensitivity Analysis: Included vs. Excluded Records",
    subtitle = paste0("Comparison of analytic sample (N=", nrow(eduimp_complete_sens),
                      ") vs. records excluded for missingness (N=", nrow(eduimp_excluded_sens), ")")
  ) %>%
  cols_align(align = "center", columns = everything()) %>%
  cols_align(align = "left", columns = "label") %>%
  tab_source_note(
    source_note = "Categorical: Chi-square test. Continuous: Wilcox Test for non-normal data."
  )

gtsave(gt_senstab, "eduimp.sensitivity.png")


########################################## table 1: demographics ###########################################

# switched to gt package bc tableone made me mad

#recode training status
eduimp_complete$training_status <- factor(
  eduimp_complete$training_status,
  levels = c(1, 2),
  labels = c("In-training", "Fully qualified")
)

# categorize variables
cat_var  <- c('country_grp', 'specialty_grp', 'training_status')
cont_var <- c('training_remaining', 'practicing_years', 'previous_programs')

vars_ordered <- c(
  'country_grp',
  'training_status',
  'training_remaining',
  'practicing_years',
  'previous_programs'
)

eduimp.tab1 <- eduimp_complete %>%
  dplyr::select(all_of(vars_ordered), specialty_grp) %>%
  tbl_summary(
    by = specialty_grp,
    type = list(
      practicing_years   ~ "continuous",
      training_remaining ~ "continuous"
    ),
    statistic = list(
      all_continuous()  ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      country_grp        ~ "Region",
      training_status    ~ "Training status",
      training_remaining ~ "Training remaining (years)",
      practicing_years   ~ "Time in practice (years)",
      previous_programs  ~ "Previous OS programs"
    ),
    missing = "no"
  ) %>%
  add_overall(last = TRUE) %>%
  add_p(
    test = list(
      all_categorical() ~ "chisq.test",
      all_continuous()  ~ "aov"
    )
  ) %>%
  bold_labels() %>%
  modify_table_styling(
    columns = everything(),
    footnote = NA                                    # wipes the footnote, so no superscript is created
  )

gt_tab1 <- eduimp.tab1 %>%
  as_gt() %>%                                        
  tab_header(
    title = "Table 1. Participant demographics stratified by specialty on NGO programs (N=704)",
    subtitle="Continuous variables reported as mean (SD), categorical as n (%)" 
    ) %>%
    cols_align(
      align   = "center",
      columns = everything()                           # center ALL columns
    ) %>%
      cols_align(align = "left", columns = "label"  #left aligns first column
  ) %>%
  tab_source_note(
    source_note = "Categorical: Chi-square test. Continuous: one-way ANOVA."
  )

gtsave(gt_tab1, "eduimp.tab1.png")

############################## table 2: cleft patient multipliers ################################

eduimp.tab2 <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summarise(
    `Annual Cleft Volume` = paste0(round(mean(cleft_patients, na.rm=TRUE), 0), 
                              " (", round(sd(cleft_patients, na.rm=TRUE), 0), ")"),
    `Percent Cleft Benefit` = paste0(round(mean(cleft_benefit, na.rm=TRUE), 0), "% (", 
                                     round(sd(cleft_benefit, na.rm=TRUE), 0), "%)"),
    `Cleft Impact Multiplier` = paste0(round(mean(cleft_impact, na.rm=TRUE), 0),
                            " (", round(sd(cleft_impact, na.rm=TRUE), 0), ")")
  ) %>%
  rename(Specialty = specialty_grp) 

# Add p-value row for cleft_impact only
aov_p <- summary(aov(cleft_impact ~ specialty_grp, data=eduimp_complete))[[1]][["Pr(>F)"]][1]

gt_tab2 <- eduimp.tab2 %>%
  gt() %>%
  tab_header(
    title = "Table 2. Cleft impact model stratified by specialty (N=704; mean (SD))"
  ) %>%
  cols_align(align = "center",   columns = everything()) %>%
  cols_align(align = "left", columns = "Specialty") %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  tab_source_note(
    source_note = paste0("One-way ANOVA for Impact Multiplier across specialties: p = ",
                         format.pval(aov_p, digits = 2, eps = 0.001), ".")
  ) 

gtsave(gt_tab2, "eduimp.tab2.png")

######################## updated table 2: cleft mult with med iqr ###################################

# helper functions: median (Q1, Q3) and mean (SD), optional suffix for percents
fmt_med <- function(x, suffix = "") {
  q <- quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  paste0(round(q[[2]], 0), suffix, " (",
         round(q[[1]], 0), suffix, ", ",
         round(q[[3]], 0), suffix, ")")
}

fmt_mean <- function(x, suffix = "") {
  paste0(round(mean(x, na.rm = TRUE), 0), suffix, " (",
         round(sd(x, na.rm = TRUE), 0), suffix, ")")
}

# summary function so stratified and overall rows are built identically
summ_cleft <- function(df) {
  df %>%
    summarise(
      vol_med  = fmt_med(cleft_patients),
      vol_mean = fmt_mean(cleft_patients),
      ben_med  = fmt_med(cleft_benefit, "%"),
      ben_mean = fmt_mean(cleft_benefit, "%"),
      imp_med  = fmt_med(cleft_impact),
      imp_mean = fmt_mean(cleft_impact)
    )
}

# stratified rows
tab2_strat <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summ_cleft() %>%
  ungroup() %>%
  mutate(Specialty = as.character(specialty_grp)) %>%
  dplyr::select(-specialty_grp)

# overall row (non-stratified)
tab2_overall <- eduimp_complete %>%
  summ_cleft() %>%
  mutate(Specialty = "Overall")

eduimp.newtab2 <- bind_rows(tab2_strat, tab2_overall) %>%
  dplyr::select(Specialty, everything())

# Kruskal-Wallis test for cleft impact multiplier across specialties
kw_p <- kruskal.test(cleft_impact ~ specialty_grp, data = eduimp_complete)$p.value

gt_newtab2 <- eduimp.newtab2 %>%
  gt() %>%
  tab_header(
    title = "Table 2. Cleft impact model stratified by specialty (N=704)"
  ) %>%
  tab_spanner(label = "Annual Cleft Volume",
              columns = c(vol_med, vol_mean)) %>%
  tab_spanner(label = "Percent Cleft Benefit",
              columns = c(ben_med, ben_mean)) %>%
  tab_spanner(label = "Cleft Impact Multiplier",
              columns = c(imp_med, imp_mean)) %>%
  cols_label(
    vol_med = "Median (IQR)", vol_mean = "Mean (SD)",
    ben_med = "Median (IQR)", ben_mean = "Mean (SD)",
    imp_med = "Median (IQR)", imp_mean = "Mean (SD)"
  ) %>%
  cols_align(align = "center", columns = everything()) %>%
  cols_align(align = "left", columns = "Specialty") %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = list(cells_column_labels(), cells_column_spanners())
  ) %>%
  # bold overall row with a line above it
  tab_style(
    style = list(
      cell_text(weight = "bold"),
      cell_borders(sides = "top", color = "black", weight = px(1.5))
    ),
    locations = cells_body(rows = Specialty == "Overall")
  ) %>%
  tab_source_note(
    source_note = "IQR = interquartile range (25th, 75th percentile); SD = standard deviation."
  ) %>%
  tab_source_note(
    source_note = paste0("Kruskal-Wallis test for Cleft Impact Multiplier across specialties: p = ",
                         format.pval(kw_p, digits = 2, eps = 0.001), ".")
  )

gtsave(gt_newtab2, "eduimp.newtab2.png")

############################## table 3: noncleft patient multipliers ################################

#make text NA actual nas
eduimp_complete <- eduimp_complete %>%
  mutate(
    nc_impact = na_if(nc_impact, "NA"),
    nc_impact = as.numeric(nc_impact)
  )

eduimp.tab3 <- eduimp_complete %>%
  mutate(across(c(noncleft_patients, noncleft_benefit, nc_impact), as.numeric)) %>% 
  group_by(specialty_grp) %>%
  summarise(
    `Annual Non-cleft Volume` = paste0(round(mean(noncleft_patients, na.rm=TRUE), 0),
                                  " (", round(sd(noncleft_patients, na.rm=TRUE), 0), ")"),
    `Percent Non-cleft Benefit` = paste0(round(mean(noncleft_benefit, na.rm=TRUE), 0), "% (", 
                                         round(sd(noncleft_benefit, na.rm=TRUE), 0), "%)"),
    `Non-cleft Impact Multiplier` = paste0(round(mean(nc_impact, na.rm=TRUE), 0),
                                " (", round(sd(nc_impact, na.rm=TRUE), 0), ")")
  ) %>%
  rename(Specialty = specialty_grp) 

# Add p-value row for nc_impact only
aov_p_nc <- summary(aov(nc_impact ~ specialty_grp, 
                        data = eduimp_complete, 
                        na.action = na.omit))[[1]][["Pr(>F)"]][1] #skip NAs

gt_tab3 <- eduimp.tab3 %>%
  gt() %>%
  tab_header(
    title = "Table 3. Non-cleft impact model stratified by specialty (N=704; mean (SD))"
  ) %>%
  cols_align(align = "center",   columns = everything()) %>%
  cols_align(align = "left", columns = "Specialty") %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) %>%
  tab_source_note(
    source_note = paste0("One-way ANOVA for Impact Multiplier across specialties: p = ",
                         format.pval(aov_p_nc, digits = 2, eps = 0.001), ".")
  ) 

gtsave(gt_tab3, "eduimp.tab3.png")

############################## updated table 3: noncleft mult w mean and med ################################

# make text NA actual NAs
eduimp_complete <- eduimp_complete %>%
  mutate(nc_impact = suppressWarnings(as.numeric(nc_impact)))

# summary function (uses fmt_med / fmt_mean from the table 2 block)
summ_nc <- function(df) {
  df %>%
    summarise(
      vol_med  = fmt_med(noncleft_patients),
      vol_mean = fmt_mean(noncleft_patients),
      ben_med  = fmt_med(noncleft_benefit, "%"),
      ben_mean = fmt_mean(noncleft_benefit, "%"),
      imp_med  = fmt_med(nc_impact),
      imp_mean = fmt_mean(nc_impact)
    )
}

eduimp_nc <- eduimp_complete %>%
  mutate(across(c(noncleft_patients, noncleft_benefit, nc_impact), as.numeric))

# stratified rows
tab3_strat <- eduimp_nc %>%
  group_by(specialty_grp) %>%
  summ_nc() %>%
  ungroup() %>%
  mutate(Specialty = as.character(specialty_grp)) %>%
  dplyr::select(-specialty_grp)

# overall row (non-stratified)
tab3_overall <- eduimp_nc %>%
  summ_nc() %>%
  mutate(Specialty = "Overall")

eduimp.newtab3 <- bind_rows(tab3_strat, tab3_overall) %>%
  dplyr::select(Specialty, everything())

# Kruskal-Wallis test for non-cleft impact multiplier (NAs omitted)
kw_p_nc <- kruskal.test(nc_impact ~ specialty_grp,
                        data = eduimp_nc,
                        na.action = na.omit)$p.value

gt_newtab3 <- eduimp.newtab3 %>%
  gt() %>%
  tab_header(
    title = "Table 3. Non-cleft impact model stratified by specialty (N=704)"
  ) %>%
  tab_spanner(label = "Annual Non-cleft Volume",
              columns = c(vol_med, vol_mean)) %>%
  tab_spanner(label = "Percent Non-cleft Benefit",
              columns = c(ben_med, ben_mean)) %>%
  tab_spanner(label = "Non-cleft Impact Multiplier",
              columns = c(imp_med, imp_mean)) %>%
  cols_label(
    vol_med = "Median (IQR)", vol_mean = "Mean (SD)",
    ben_med = "Median (IQR)", ben_mean = "Mean (SD)",
    imp_med = "Median (IQR)", imp_mean = "Mean (SD)"
  ) %>%
  cols_align(align = "center", columns = everything()) %>%
  cols_align(align = "left", columns = "Specialty") %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = list(cells_column_labels(), cells_column_spanners())
  ) %>%
  tab_style(
    style = list(
      cell_text(weight = "bold"),
      cell_borders(sides = "top", color = "black", weight = px(1.5))
    ),
    locations = cells_body(rows = Specialty == "Overall")
  ) %>%
  tab_source_note(
    source_note = "IQR = interquartile range (25th, 75th percentile); SD = standard deviation."
  ) %>%
  tab_source_note(
    source_note = paste0("Kruskal-Wallis test for Non-cleft Impact Multiplier across specialties: p = ",
                         format.pval(kw_p_nc, digits = 2, eps = 0.001), ".")
  )

gtsave(gt_newtab3, "eduimp.newtab3.png")

######################## Regressions for variables of influence ##################################

# cleft impact is a count*cont variable with right skewedness
# using log transformed linear regression

# Log transform impact variable
eduimp_complete <- eduimp_complete %>%
  mutate(log_impact = log(cleft_impact + 0.1)) #plus 0.1 due to zeroes

# Check distribution
hist(eduimp_complete$log_impact) # normalish

# univariate analysis with linear reg
spec_lm <- glm(log_impact ~ specialty_grp,
               family = gaussian(link = "identity"),
               data = eduimp_complete)
trst_lm <- glm(log_impact ~ training_status,
               family = gaussian(link = "identity"),
               data = eduimp_complete)
prev_lm <- glm(log_impact ~ previous_programs,
               family = gaussian(link = "identity"),
               data = eduimp_complete)
ctry_lm <- glm(log_impact ~ country_grp,
               family = gaussian(link = "identity"),
               data = eduimp_complete)
null_lm <- glm(log_impact ~ 1, 
               family = gaussian(link = "identity"),
               data=eduimp_complete)

# Refit null model on only prev rows
used_rows <- as.integer(rownames(prev_lm$model))
prev_null <- lm(formula = log_impact ~ 1,
                    data = eduimp_complete[used_rows, ],)

# LRTs for significance
lrtest(spec_lm, null_lm) #specialty is sig (p=0.0001) --> include
lrtest(trst_lm, null_lm) #training status is sig (p=0.037) --> include
lrtest(prev_lm, prev_null) #previous programs is not sig (p=0.87) --> don't need to include
lrtest(ctry_lm, null_lm) #region is sig (p<0.001) --> include



################ supp. table to compare  coefs and p-vals for univ models #########################

# exponentiate each model to get means
tab_spec <- tbl_regression(spec_lm, exponentiate = TRUE) %>%
  add_global_p(keep = FALSE)  # replaces individual p-values with LRT p-value

tab_trst <- tbl_regression(trst_lm, exponentiate = TRUE) %>%
  add_global_p(keep = FALSE)

tab_prev <- tbl_regression(prev_lm, exponentiate = TRUE) %>%
  add_global_p(keep = FALSE)

tab_ctry <- tbl_regression(ctry_lm, exponentiate = TRUE) %>%
  add_global_p(keep = FALSE)

# stack all four tables
eduimp.supptab <- tbl_stack(
  list(tab_spec, tab_trst, tab_prev, tab_ctry)
) %>%
  modify_header(
    label ~ "**Variable**",
    estimate ~ "**GMR**",        # geometric mean ratio
    conf.low ~ "**95% CI**",    
    p.value ~ "**p-value**"
  ) %>%
  modify_caption("Supplemental Table. Univariate Log-transformed Linear Regression for Cleft Impact") %>%
  bold_labels() %>%
  italicize_levels()

eduimp.supptab %>%
  as_kable_extra(booktabs = TRUE) %>%
  kable_styling(font_size = 15) %>%
  save_kable("eduimp.supptab.png")

############################ interaction models #######################################
############### multiple regression models to training status and specialty

# make binary specialty dummy variables
eduimp_complete <- eduimp_complete %>%
  mutate(
    op_dv    = if_else(specialty_grp == "Operative",         1L, 0L),
    nurse_dv = if_else(specialty_grp == "Nurses",            1L, 0L),
    pp_dv    = if_else(specialty_grp == "Pre/post Operative", 1L, 0L),
    aux_dv   = if_else(specialty_grp == "Auxiliary Care",    1L, 0L)
  )

# fit dummy specialty intxn models
### operative
op_itxn <- glm(log_impact ~ country_grp + op_dv*training_status,
               family = gaussian(link = "identity"),
               data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(op_itxn, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### nurse
nurse_itxn <- glm(log_impact ~ country_grp + nurse_dv*training_status,
                  family = gaussian(link = "identity"),
                  data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(nurse_itxn, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### prepost
pp_itxn <- glm(log_impact ~ country_grp + pp_dv*training_status,
               family = gaussian(link = "identity"),
               data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(pp_itxn, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### auxiliary
aux_itxn <- glm(log_impact ~ country_grp + aux_dv*training_status,
                family = gaussian(link = "identity"),
                data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(aux_itxn, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)



############################ impact by training status and specialty ####################

# set specialty order, then fit ONE model with the full interaction
eduimp_complete <- eduimp_complete %>%
  mutate(specialty_grp = factor(specialty_grp,
                                levels = c("Operative", "Nurses",
                                           "Pre/post Operative", "Auxiliary Care")))

int_mod <- lm(log_impact ~ country_grp + specialty_grp * training_status,
              data = eduimp_complete)

# global test of the interaction (does the training effect differ by specialty?)
anova(update(int_mod, . ~ . - specialty_grp:training_status), int_mod)

# fully qualified vs in-training WITHIN each specialty (region-adjusted)
emm_trst <- emmeans(int_mod, ~ training_status | specialty_grp)
contr    <- contrast(emm_trst, method = "revpairwise")   # Fully qualified - In-training

contr_df <- summary(contr, infer = TRUE, adjust = "none") %>%
  as.data.frame() %>%
  mutate(
    GMR      = exp(estimate),     # model is on the log scale, so exponentiate
    GMR_low  = exp(lower.CL),
    GMR_high = exp(upper.CL),
    p_raw    = p.value
  )

interaction_results <- contr_df %>%
  transmute(specialty = as.character(specialty_grp),
            estimate = GMR, conf.low = GMR_low, conf.high = GMR_high,
            label = paste0(round(GMR, 2), " (", round(GMR_low, 2), ", ", round(GMR_high, 2), ")"))

# same structure your table 4 / figure 3 code already expects
pvals <- contr_df %>%
  mutate(p.value = format.pval(p_raw, digits = 2, eps = 0.001)) %>%
  dplyr::select(specialty_grp, p.value) %>%
  mutate(specialty_grp = as.character(specialty_grp)) %>%
  rename(" " = specialty_grp)

#table 4 spec rows trst columns
eduimp.tab4 <- eduimp_complete %>%
  group_by(specialty_grp, training_status) %>%
  summarise(
    mean = round(mean(cleft_impact, na.rm = TRUE), 0),
    sd   = round(sd(cleft_impact, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  mutate(value = sprintf("%.0f (%.0f)", mean, sd)) %>%
  dplyr::select(-mean, -sd) %>%
  pivot_wider(
    names_from = training_status,
    values_from = value
  )

#manually add overall 
overall <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summarise(
    Overall = sprintf(
      "%.0f (%.0f)",
      mean(cleft_impact, na.rm = TRUE),
      sd(cleft_impact, na.rm = TRUE)
    ),
    .groups = "drop"
  )

#combine with trst
eduimp.tab4 <- eduimp.tab4 %>%
  left_join(overall, by = "specialty_grp") %>%
  dplyr::select(specialty_grp, `In-training`, `Fully qualified`, Overall) %>%
  rename(" " = specialty_grp)         

# Extract p-values for the training status effect within each specialty
pvals <- data.frame(
  ` ` = c("Operative", "Nurses", "Pre/post Operative", "Auxiliary Care"),
  p.value = c(
    broom::tidy(op_itxn) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(nurse_itxn) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(pp_itxn) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(aux_itxn) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value)
  ),
  check.names = FALSE
) %>%
  mutate(p.value = format.pval(p.value, digits = 2, eps = 0.001))



# Join to table
eduimp.tab4 <- eduimp.tab4 %>%
  left_join(pvals, by = " ")

# Formatted table
gt_tbl4 <- eduimp.tab4 %>%
  gt() %>%
  tab_header(
    title = "Table 4. Cleft Impact Multipliers by Specialty and Training Status (mean(SD))"
  ) %>%
  cols_label(p.value = "p-value") %>%
  cols_align(
    align = "center",
    columns = c("In-training", "Fully qualified", "Overall", "p.value")
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels() 
    ) %>%
  tab_source_note(
    source_note = "P-value from log-transformed linear regression comparing fully qualified to in-training within each specialty, adjusted for region."
  )

gtsave(gt_tbl4, "eduimp.tab4.png")



############## figure 3: cl mult strat trst spec ###############

plot_data <- eduimp_complete %>%
  group_by(specialty_grp, training_status) %>%
  summarise(
    n           = n(),
    mean_impact = mean(cleft_impact, na.rm = TRUE),
    se          = sd(cleft_impact, na.rm = TRUE) / sqrt(n),
    ci          = qt(0.975, df = n - 1) * se,
    .groups = "drop"
  )

overall_data <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summarise(
    n           = n(),
    mean_impact = mean(cleft_impact, na.rm = TRUE),
    se          = sd(cleft_impact, na.rm = TRUE) / sqrt(n),
    ci          = qt(0.975, df = n - 1) * se,
    .groups = "drop"
  ) %>%
  mutate(training_status = "Overall")

plot_data <- bind_rows(plot_data, overall_data) %>%
  mutate(training_status = factor(training_status,
                                  levels = c("In-training", "Fully qualified", "Overall")))

# p-values on the axis labels (names now match the new pvals)
pval_vec    <- setNames(pvals$p.value, pvals$` `)
axis_labels <- setNames(paste0(names(pval_vec), "\np = ", pval_vec), names(pval_vec))

ggplot(plot_data, aes(x = specialty_grp, y = mean_impact, fill = training_status)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.75), width = 0.65) +
  geom_errorbar(aes(ymin = mean_impact - ci, ymax = mean_impact + ci),
                position = position_dodge(width = 0.75), width = 0.2) +
  geom_text(aes(y = 0, label = paste0("n=", n)),
            position = position_dodge(width = 0.75),
            vjust = 1.4, size = 2.8) +
  scale_x_discrete(labels = axis_labels) +
  scale_fill_manual(values = c("In-training" = "#90529c",
                               "Fully qualified" = "#2c792d",
                               "Overall" = "#808080")) +
  labs(x = NULL, y = "Mean Cleft Multiplier", fill = NULL,
       title = "Figure 3. Cleft Multiplier Stratified by Specialty and Training Status",
       subtitle = "Bars are cleft multiplier mean with 95% CI ~ T; P-values from log-transformation") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 15, hjust = 1))
ggsave("eduimp.fig3a.png", width = 7, height = 5)


################################overal multipliers ########################################
cleftmult <- eduimp_complete %>%
  summarise(
    `Annual Cleft Volume` = paste0(round(mean(cleft_patients, na.rm=TRUE), 0), 
                                   " (", round(sd(cleft_patients, na.rm=TRUE), 0), ")"),
    `Percent Cleft Benefit` = paste0(round(mean(cleft_benefit, na.rm=TRUE), 0), "% (", 
                                     round(sd(cleft_benefit, na.rm=TRUE), 0), "%)"),
    `Cleft Impact Multiplier` = paste0(round(mean(cleft_impact, na.rm=TRUE), 0),
                                       " (", round(sd(cleft_impact, na.rm=TRUE), 0), ")")
  ) 

ncmult <- eduimp_complete %>%
  mutate(across(c(noncleft_patients, noncleft_benefit, nc_impact), as.numeric)) %>% 
  summarise(
    `Annual Non-cleft Volume` = paste0(round(mean(noncleft_patients, na.rm=TRUE), 0),
                                       " (", round(sd(noncleft_patients, na.rm=TRUE), 0), ")"),
    `Percent Non-cleft Benefit` = paste0(round(mean(noncleft_benefit, na.rm=TRUE), 0), "% (", 
                                         round(sd(noncleft_benefit, na.rm=TRUE), 0), "%)"),
    `Non-cleft Impact Multiplier` = paste0(round(mean(nc_impact, na.rm=TRUE), 0),
                                           " (", round(sd(nc_impact, na.rm=TRUE), 0), ")")
  ) 

########################### formatting into word tables ###############################
library(flextable)
library(officer)

# Table 1
ft_tab1 <- eduimp.tab1 %>%
  as_flex_table() %>%
  set_caption("Table 1. Participant demographics stratified by specialty on NGO programs (N=704)") %>%
  autofit()

# Supplemental table
ft_supptab <- eduimp.supptab %>%
  as_flex_table() %>%
  set_caption("Supplemental Table. Univariate Log-transformed Linear Regression for Cleft Impact") %>%
  autofit()

# shared border for the line above the Overall row
overall_border <- fp_border(color = "black", width = 1.5)

# Updated Table 2
ft_tab2 <- eduimp.newtab2 %>%
  flextable() %>%
  set_header_labels(
    Specialty = "Specialty",
    vol_med = "Median (IQR)", vol_mean = "Mean (SD)",
    ben_med = "Median (IQR)", ben_mean = "Mean (SD)",
    imp_med = "Median (IQR)", imp_mean = "Mean (SD)"
  ) %>%
  add_header_row(
    values    = c("Specialty", "Annual Cleft Volume", "Percent Cleft Benefit",
                  "Cleft Impact Multiplier"),
    colwidths = c(1, 2, 2, 2)
  ) %>%
  merge_v(part = "header") %>%
  set_caption("Table 2. Cleft impact model stratified by specialty (N=704)") %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  align(j = "Specialty", align = "left", part = "all") %>%
  bold(i = ~ Specialty == "Overall") %>%
  hline(i = nrow(eduimp.newtab2) - 1, border = overall_border) %>%
  add_footer_lines("IQR = interquartile range (25th, 75th percentile); SD = standard deviation.") %>%
  add_footer_lines(paste0("Kruskal-Wallis test for Cleft Impact Multiplier across specialties: p = ",
                          format.pval(kw_p, digits = 2, eps = 0.001), ".")) %>%
  autofit()

# Updated Table 3
ft_tab3 <- eduimp.newtab3 %>%
  flextable() %>%
  set_header_labels(
    Specialty = "Specialty",
    vol_med = "Median (IQR)", vol_mean = "Mean (SD)",
    ben_med = "Median (IQR)", ben_mean = "Mean (SD)",
    imp_med = "Median (IQR)", imp_mean = "Mean (SD)"
  ) %>%
  add_header_row(
    values    = c("Specialty", "Annual Non-cleft Volume", "Percent Non-cleft Benefit",
                  "Non-cleft Impact Multiplier"),
    colwidths = c(1, 2, 2, 2)
  ) %>%
  merge_v(part = "header") %>%
  set_caption("Table 3. Non-cleft impact model stratified by specialty (N=704)") %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  align(j = "Specialty", align = "left", part = "all") %>%
  bold(i = ~ Specialty == "Overall") %>%
  hline(i = nrow(eduimp.newtab3) - 1, border = overall_border) %>%
  add_footer_lines("IQR = interquartile range (25th, 75th percentile); SD = standard deviation.") %>%
  add_footer_lines(paste0("Kruskal-Wallis test for Non-cleft Impact Multiplier across specialties: p = ",
                          format.pval(kw_p_nc, digits = 2, eps = 0.001), ".")) %>%
  autofit()

# Table 4
ft_tab4 <- eduimp.tab4 %>%
  flextable() %>%
  set_caption("Table 4. Cleft Impact Multipliers by Specialty and Training Status (mean(SD))") %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  set_header_labels(p.value = "p-value") %>%
  add_footer_lines("P-value from log-transformed linear regression comparing fully qualified to in-training within each specialty, adjusted for region.") %>%
  autofit()

# All tables in one document
save_as_docx(
  "Table 1" = ft_tab1,
  "Table 2" = ft_tab2,
  "Table 3" = ft_tab3,
  "Table 4" = ft_tab4,
  "Supplemental Table" = ft_supptab,
  path = "eduimp_tables.docx"
)

################################# log transformation testing ########################################

# Log transform of 0.05
eduimp_complete <- eduimp_complete %>%
  mutate(log05_impact = log(cleft_impact + 0.05)) 

# Log transform of 0.5
eduimp_complete <- eduimp_complete %>%
  mutate(log5_impact = log(cleft_impact + 0.5)) 

# Log transform of 1.0
eduimp_complete <- eduimp_complete %>%
  mutate(log1_impact = log(cleft_impact + 1.0)) 

#check distributions
par(mfrow = c(2, 2), oma = c(0, 0, 2, 0))
hist(eduimp_complete$log_impact,
     main="log(impact + 0.1)")
hist(eduimp_complete$log05_impact,
     main="log(impact + 0.05)")
hist(eduimp_complete$log5_impact,
     main="log(impact + 0.5)")
hist(eduimp_complete$log1_impact,
     main="log(impact + 1.0)")
mtext("Distribution of log-transformed cleft impact by offset", outer = TRUE, cex = 1.2)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))

############### multiple regression models with diff log trans

# fit dummy specialty intxn models

## 0.05 transformation

### operative 
op_itxn05 <- glm(log05_impact ~ country_grp + op_dv*training_status,
               family = gaussian(link = "identity"),
               data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(op_itxn05, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### nurse
nurse_itxn05 <- glm(log05_impact ~ country_grp + nurse_dv*training_status,
                  family = gaussian(link = "identity"),
                  data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(nurse_itxn05, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### prepost
pp_itxn05 <- glm(log05_impact ~ country_grp + pp_dv*training_status,
               family = gaussian(link = "identity"),
               data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(pp_itxn05, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### auxiliary
aux_itxn05 <- glm(log05_impact ~ country_grp + aux_dv*training_status,
                family = gaussian(link = "identity"),
                data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(aux_itxn05, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)



############################ supptab 0.05 transformation ####################

eduimp.log05 <- eduimp_complete %>%
  group_by(specialty_grp, training_status) %>%
  summarise(
    mean = round(mean(cleft_impact, na.rm = TRUE), 0),
    sd   = round(sd(cleft_impact, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  mutate(value = sprintf("%.0f (%.0f)", mean, sd)) %>%
  dplyr::select(-mean, -sd) %>%
  pivot_wider(
    names_from = training_status,
    values_from = value
  )

#manually add overall 
overall <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summarise(
    Overall = sprintf(
      "%.0f (%.0f)",
      mean(cleft_impact, na.rm = TRUE),
      sd(cleft_impact, na.rm = TRUE)
    ),
    .groups = "drop"
  )

#combine with trst
eduimp.log05 <- eduimp.log05 %>%
  left_join(overall, by = "specialty_grp") %>%
  dplyr::select(specialty_grp, `In-training`, `Fully qualified`, Overall) %>%
  rename(" " = specialty_grp)         

# Extract p-values for the training status effect within each specialty
pvals <- data.frame(
  ` ` = c("Operative", "Nurses", "Pre/post Operative", "Auxiliary Care"),
  p.value = c(
    broom::tidy(op_itxn05) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(nurse_itxn05) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(pp_itxn05) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(aux_itxn05) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value)
  ),
  check.names = FALSE
) %>%
  mutate(p.value = format.pval(p.value, digits = 2, eps = 0.001))



# Join to table
eduimp.log05 <- eduimp.log05 %>%
  left_join(pvals, by = " ")

# Formatted table
gt_log05 <- eduimp.log05 %>%
  gt() %>%
  tab_header(
    title = "Supplementary Table. Log+0.05 Transformed Cleft Impact Multipliers by Specialty and Training Status (mean(SD))"
  ) %>%
  cols_label(p.value = "p-value") %>%
  cols_align(
    align = "center",
    columns = c("In-training", "Fully qualified", "Overall", "p.value")
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels() 
  ) %>%
  tab_source_note(
    source_note = "P-value from log-transformed linear regression comparing fully qualified to in-training within each specialty, adjusted for region."
  )

gtsave(gt_log05, "eduimp.log05.png")


############################ supptab 0.5 transformation ####################

# fit dummy specialty intxn models

## 0.5 transformation

### operative 
op_itxn5 <- glm(log5_impact ~ country_grp + op_dv*training_status,
                 family = gaussian(link = "identity"),
                 data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(op_itxn5, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### nurse
nurse_itxn5 <- glm(log5_impact ~ country_grp + nurse_dv*training_status,
                    family = gaussian(link = "identity"),
                    data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(nurse_itxn5, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### prepost
pp_itxn5 <- glm(log5_impact ~ country_grp + pp_dv*training_status,
                 family = gaussian(link = "identity"),
                 data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(pp_itxn5, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### auxiliary
aux_itxn5 <- glm(log5_impact ~ country_grp + aux_dv*training_status,
                  family = gaussian(link = "identity"),
                  data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(aux_itxn5, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

#log5 tables

eduimp.log5 <- eduimp_complete %>%
  group_by(specialty_grp, training_status) %>%
  summarise(
    mean = round(mean(cleft_impact, na.rm = TRUE), 0),
    sd   = round(sd(cleft_impact, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  mutate(value = sprintf("%.0f (%.0f)", mean, sd)) %>%
  dplyr::select(-mean, -sd) %>%
  pivot_wider(
    names_from = training_status,
    values_from = value
  )

#manually add overall 
overall <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summarise(
    Overall = sprintf(
      "%.0f (%.0f)",
      mean(cleft_impact, na.rm = TRUE),
      sd(cleft_impact, na.rm = TRUE)
    ),
    .groups = "drop"
  )

#combine with trst
eduimp.log5 <- eduimp.log5 %>%
  left_join(overall, by = "specialty_grp") %>%
  dplyr::select(specialty_grp, `In-training`, `Fully qualified`, Overall) %>%
  rename(" " = specialty_grp)         

# Extract p-values for the training status effect within each specialty
pvals <- data.frame(
  ` ` = c("Operative", "Nurses", "Pre/post Operative", "Auxiliary Care"),
  p.value = c(
    broom::tidy(op_itxn5) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(nurse_itxn5) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(pp_itxn5) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(aux_itxn5) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value)
  ),
  check.names = FALSE
) %>%
  mutate(p.value = format.pval(p.value, digits = 2, eps = 0.001))



# Join to table
eduimp.log5 <- eduimp.log5 %>%
  left_join(pvals, by = " ")

# Formatted table
gt_log5 <- eduimp.log5 %>%
  gt() %>%
  tab_header(
    title = "Supplementary Table. Log+0.5 Transformed Cleft Impact Multipliers by Specialty and Training Status (mean(SD))"
  ) %>%
  cols_label(p.value = "p-value") %>%
  cols_align(
    align = "center",
    columns = c("In-training", "Fully qualified", "Overall", "p.value")
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels() 
  ) %>%
  tab_source_note(
    source_note = "P-value from log-transformed linear regression comparing fully qualified to in-training within each specialty, adjusted for region."
  )

gtsave(gt_log5, "eduimp.log5.png")

############################ supptab 1.0 transformation ####################

# fit dummy specialty intxn models

## 1.0 transformation

### operative 
op_itxn1 <- glm(log1_impact ~ country_grp + op_dv*training_status,
                family = gaussian(link = "identity"),
                data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(op_itxn1, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### nurse
nurse_itxn1 <- glm(log1_impact ~ country_grp + nurse_dv*training_status,
                   family = gaussian(link = "identity"),
                   data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(nurse_itxn1, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### prepost
pp_itxn1 <- glm(log1_impact ~ country_grp + pp_dv*training_status,
                family = gaussian(link = "identity"),
                data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(pp_itxn1, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

### auxiliary
aux_itxn1 <- glm(log1_impact ~ country_grp + aux_dv*training_status,
                 family = gaussian(link = "identity"),
                 data=eduimp_complete)

# summary table of exponentiated results
broom::tidy(aux_itxn1, exp=TRUE, conf.int=TRUE) %>%
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  mutate(p.value=format.pval(p.value, digits=2)) %>%
  knitr::kable(digits=2)

#log1 tables

eduimp.log1 <- eduimp_complete %>%
  group_by(specialty_grp, training_status) %>%
  summarise(
    mean = round(mean(cleft_impact, na.rm = TRUE), 0),
    sd   = round(sd(cleft_impact, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  mutate(value = sprintf("%.0f (%.0f)", mean, sd)) %>%
  dplyr::select(-mean, -sd) %>%
  pivot_wider(
    names_from = training_status,
    values_from = value
  )

#manually add overall 
overall <- eduimp_complete %>%
  group_by(specialty_grp) %>%
  summarise(
    Overall = sprintf(
      "%.0f (%.0f)",
      mean(cleft_impact, na.rm = TRUE),
      sd(cleft_impact, na.rm = TRUE)
    ),
    .groups = "drop"
  )

#combine with trst
eduimp.log1 <- eduimp.log1 %>%
  left_join(overall, by = "specialty_grp") %>%
  dplyr::select(specialty_grp, `In-training`, `Fully qualified`, Overall) %>%
  rename(" " = specialty_grp)         

# Extract p-values for the training status effect within each specialty
pvals <- data.frame(
  ` ` = c("Operative", "Nurses", "Pre/post Operative", "Auxiliary Care"),
  p.value = c(
    broom::tidy(op_itxn1) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(nurse_itxn1) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(pp_itxn1) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value),
    broom::tidy(aux_itxn1) %>% 
      filter(term == "training_statusFully qualified") %>% pull(p.value)
  ),
  check.names = FALSE
) %>%
  mutate(p.value = format.pval(p.value, digits = 2, eps = 0.001))



# Join to table
eduimp.log1 <- eduimp.log1 %>%
  left_join(pvals, by = " ")

# Formatted table
gt_log1 <- eduimp.log1 %>%
  gt() %>%
  tab_header(
    title = "Supplementary Table. Log+1.0 Transformed Cleft Impact Multipliers by Specialty and Training Status (mean(SD))"
  ) %>%
  cols_label(p.value = "p-value") %>%
  cols_align(
    align = "center",
    columns = c("In-training", "Fully qualified", "Overall", "p.value")
  ) %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels() 
  ) %>%
  tab_source_note(
    source_note = "P-value from log-transformed linear regression comparing fully qualified to in-training within each specialty, adjusted for region."
  )

gtsave(gt_log1, "eduimp.log1.png")


################################# code i didn't use </3 #############################################
#### figure: forest plot of itxn 
# # Create labels
# interaction_results <- bind_rows(
#   broom::tidy(op_itxn, exponentiate = TRUE, conf.int = TRUE) %>%
#     filter(grepl("op_dv", term) & grepl("training_status", term)) %>%
#     mutate(specialty = "Operative"),
#   
#   broom::tidy(nurse_itxn, exponentiate = TRUE, conf.int = TRUE) %>%
#     filter(grepl("nurse_dv", term) & grepl("training_status", term)) %>%
#     mutate(specialty = "Nurses"),
#   
#   broom::tidy(pp_itxn, exponentiate = TRUE, conf.int = TRUE) %>%
#     filter(grepl("pp_dv", term) & grepl("training_status", term)) %>%
#     mutate(specialty = "Pre/post Operative"),
#   
#   broom::tidy(aux_itxn, exponentiate = TRUE, conf.int = TRUE) %>%
#     filter(grepl("aux_dv", term) & grepl("training_status", term)) %>%
#     mutate(specialty = "Auxiliary Care")
# ) %>%
#   dplyr::select(specialty, estimate, conf.low, conf.high, p.value) %>%
#   mutate(
#     p.value = format.pval(p.value, digits = 2, eps = 0.001),
#     label = paste0(round(estimate, 2), 
#                    " (", round(conf.low, 2), 
#                    ", ", round(conf.high, 2), ")")
#   )
# 
# # Forest plot with labels
# eduimp_fig1 <- ggplot(interaction_results, aes(x = estimate, y = specialty)) +
#   geom_point(size = 3) +
#   geom_errorbar(aes(xmin = conf.low, xmax = conf.high), height = 0.2) +
#   geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
#   geom_text(aes(label = label), 
#             hjust = 0.5,        # right/left
#             vjust = 2.2,        # above/below
#             size = 3.5) +
#   #scale_x_continuous(expand = expansion(mult = c(0.1, 0.4))) +
#   labs(
#     x = "GMR",
#     y = NULL,
#     title = "Figure 2. Effect of Training Status on Cleft Impact by Specialty",
#     caption = "GMR = geometric mean ratio; reference = in-training within each specialty"
#   ) +
#   theme_minimal(base_size = 10) +
#   theme(
#     plot.title.position = "plot", 
#     plot.title = element_text(hjust = 0.5),
#     plot.caption = element_text(hjust = 0.5, face = "italic", color = "gray40", size = 10)
#   )
# 
# #save plot
# ggsave("eduimp.fig2.png")
# kbl(eduimp.nc,
#     caption = paste0("Table 3. Non-cleft impact model by specialty (Mean(SD) (p<0.001)"),
#     booktabs = TRUE, align = 'cccc',
#     col.names = c("Specialty", 
#                   "Annual Volume", 
#                   "Percent Benefit", 
#                   "Impact Multiplier")) %>%
#   kable_styling(font_size = 15, latex_options = "HOLD_position") %>%
#   save_kable("eduimp.nctab.png")
# create the two strata by training status (EM)
# edu_fq   <- eduimp_complete %>% filter(training_status == 1)
# edu_it <- eduimp_complete %>% filter(training_status == 0)
# 
# # fully qualified models (training_status = 1)
# spec_op_fq <- zeroinfl(formula = cleft_impact ~ op_dv + previous_programs + country_grp,
#                       data = edu_fq, dist = "negbin")
# 
# spec_nurse_fq <- zeroinfl(formula = cleft_impact ~ nurse_dv + previous_programs + country_grp,
#                          data = edu_fq, dist = "negbin")
# 
# spec_pp_fq <- zeroinfl(formula = cleft_impact ~ pp_dv + previous_programs + country_grp,
#                       data = edu_fq, dist = "negbin")
# 
# spec_aux_fq <- zeroinfl(formula = cleft_impact ~ aux_dv + previous_programs + country_grp,
#                        data = edu_fq, dist = "negbin")
# 
# # in-training models (training_status = 0)
# spec_op_it <- zeroinfl(formula = cleft_impact ~ op_dv + previous_programs + country_grp,
#                       data = edu_it, dist = "negbin")
# 
# spec_nurse_it <- zeroinfl(formula = cleft_impact ~ nurse_dv + previous_programs + country_grp,
#                          data = edu_it, dist = "negbin")
# 
# spec_pp_it <- zeroinfl(formula = cleft_impact ~ pp_dv + previous_programs + country_grp,
#                       data = edu_it, dist = "negbin")
# 
# spec_aux_it <- zeroinfl(formula = cleft_impact ~ aux_dv + previous_programs + country_grp,
#                        data = edu_it, dist = "negbin")


# ##### marginal means model
# 
# #fit single model
# mm_nb <- glm.nb(cleft_impact ~ specialty_grp*training_status + previous_programs,
#                 data=eduimp_complete)
# 
# #get marginal emans
# mm_emm <- emmeans(mm_nb, 
#                   ~ specialty_grp*training_status,
#                   type="response") #back transforms
# 
# #add RRs directly from emmeans
# rr <- emmeans(mm_nb, ~ training_status | specialty_grp) %>%
#   pairs(type = "response") %>%
#   confint(rr) %>% #add cis
#   as.data.frame() #put in df for later
# 
# ### all in report in table
# 
# #format marginal means
# mm_df <- as.data.frame(mm_emm)
# 
# mm_wide <- mm_df %>%
#   dplyr::select(specialty_grp, training_status, response, asymp.LCL, asymp.UCL) %>% #add CI
#   pivot_wider(
#     names_from = training_status,
#     values_from = c(response, asymp.LCL, asymp.UCL),
#     names_prefix = "trst_"
#   )
# 
# #format rate ratios
# rr_df <- rr %>%
#   rename(
#     RR = ratio,
#     RR_lower = asymp.LCL,
#     RR_upper = asymp.UCL
#   ) %>%
#   dplyr::select(specialty_grp, RR, RR_lower, RR_upper)
# 
# #merge two dfs
# tab3 <- mm_wide %>%
#   left_join(rr_df, by = "specialty_grp")
# 
# tab3 <- tab3 %>%
#   mutate(
#     across(starts_with("response"), ~ round(.x, 2)),
#     across(starts_with("RR"), ~ round(.x, 2))
#   )
# 
# tab3 <- tab3 %>%
#   mutate(
#     in_training = paste0(response_trst_1, " (", asymp.LCL_trst_1, ", ", asymp.UCL_trst_1, ")"),
#     fully_qualified = paste0(response_trst_2, " (", asymp.LCL_trst_2, ", ", asymp.UCL_trst_2, ")"),
#     RR_ci = paste0(RR, " (", RR_lower, ", ", RR_upper, ")")
#   ) %>%
#   dplyr::select(specialty_grp, in_training, fully_qualified, RR_ci)
# 
# tab3
# 

# fit nb models for each specialty with interaction term

# # # for each combo, check for disperson -> if overdispersed (Var>mean), use quasi/neg bin
# # 
# # # pt impact and training status
# # 
# # #table of variance & mean
# # eduimp_complete %>%
# #   group_by(training_status) %>%
# #   summarize(mean=mean(cleft_impact, na.rm=TRUE),
# #             variance=var(cleft_impact, na.rm=TRUE),
# #             n=n()) %>%
# #   ungroup() %>%
# #   arrange(training_status) %>%
# #   head() %>%
# #   knitr::kable(digits=2) #var>mean, evidence of OD
# # 
# # # poisson reg pt impact and training status
# # 
# # trst_cleftPois = glm(formula=cleft_impact ~ training_status,
# #                      family="poisson",
# #                      data=eduimp_complete)
# # # check overdispersion from poisson with threshold of >1.5
# # 
# # trst_cleftPois$deviance/trst_cleftPois$df.residual #greater than 1.5 confirms OD
# # 
# # #repeat OD check for other variables (prev programs, country, specialty)
# # 
# # #previous program
# # eduimp_complete %>%
# #   group_by(previous_programs) %>%
# #   summarize(mean=mean(cleft_impact, na.rm=TRUE),
# #             variance=var(cleft_impact, na.rm=TRUE),
# #             n=n()) %>%
# #   ungroup() %>%
# #   arrange(previous_programs) %>%
# #   knitr::kable(digits=2) #var>mean for most
# # 
# # prev_cleftPois = glm(formula=cleft_impact ~ previous_programs,
# #                      family="poisson",
# #                      data=eduimp_complete)
# # prev_cleftPois$deviance/prev_cleftPois$df.residual #>1.5, evidence of OD
# # 
# # # specialty
# # 
# # eduimp_complete %>%
# #   group_by(specialty_grp) %>%
# #   summarize(mean=mean(cleft_impact, na.rm=TRUE),
# #             variance=var(cleft_impact, na.rm=TRUE),
# #             n=n()) %>%
# #   ungroup() %>%
# #   arrange(specialty_grp) %>%
# #   knitr::kable(digits=2) #var>mean, evidence of OD
# # 
# # spec_cleftPois = glm(formula=cleft_impact ~ specialty_grp,
# #                      family="poisson",
# #                      data=eduimp_complete)
# # spec_cleftPois$deviance/spec_cleftPois$df.residual #>1.5, evidence of OD
# # 
# # 
# # # country
# # 
# # eduimp_complete %>%
# #   group_by(country_grp) %>%
# #   summarize(mean=mean(cleft_impact, na.rm=TRUE),
# #             variance=var(cleft_impact, na.rm=TRUE),
# #             n=n()) %>%
# #   ungroup() %>%
# #   arrange(country_grp) %>%
# #   knitr::kable(digits=2) #evidence of OD
# # 
# # ctry_cleftPois = glm(formula=cleft_impact ~ country_grp,
# #                      family="poisson",
# #                      data=eduimp_complete)
# # ctry_cleftPois$deviance/ctry_cleftPois$df.residual #evidence of OD
# # 
# # # as suspected, we have lots of dispersion -> proceed with neg bin
# # 
# # ## neg bins without zero inflation 
# # 
# # # training status negbin
# # trst_cleftNB <- glm.nb(formula = cleft_impact ~ training_status,
# #                        data = eduimp_complete)
# # summary(trst_cleftNB)
# # AIC(trst_cleftNB)
# # 
# # # prev program negbin
# # prev_cleftNB <- glm.nb(formula = cleft_impact ~ previous_programs,
# #                        data = eduimp_complete)
# # summary(prev_cleftNB)
# # AIC(prev_cleftNB)
# # 
# # # specialty negbin
# # spec_cleftNB <- glm.nb(formula = cleft_impact ~ specialty_grp,
# #                        data = eduimp_complete)
# # summary(spec_cleftNB)
# # AIC(spec_cleftNB)
# # 
# # # country neg bin
# # 
# # ctry_cleftNB <- glm.nb(formula = cleft_impact ~ country_grp,
# #                        data = eduimp_complete)
# # summary(ctry_cleftNB)
# # AIC(ctry_cleftNB)
# 
# # ## neg bins with zero inflation --> using neg bins
# # 
# # # training status ZINB
# # trst_cleftZINB <- zeroinfl(formula = cleft_impact ~ training_status,
# #                            dist = "negbin",
# #                            data = eduimp_complete)
# # summary(trst_cleftZINB)
# # AIC(trst_cleftZINB)
# # 
# # # prev programs ZINB
# # prev_cleftZINB <- zeroinfl(formula = cleft_impact ~ previous_programs,
# #                            dist = "negbin",
# #                            data = eduimp_complete)
# # summary(prev_cleftZINB)
# # AIC(prev_cleftZINB)
# # 
# # # specialty ZINB
# # spec_cleftZINB <- zeroinfl(formula = cleft_impact ~ specialty_grp,
# #                            dist = "negbin",
# #                            data = eduimp_complete)
# # summary(spec_cleftZINB)
# # AIC(spec_cleftZINB)
# # 
# # # country ZINB
# # ctry_cleftZINB <- zeroinfl(formula = cleft_impact ~ country_grp,
# #                            dist = "negbin",
# #                            data = eduimp_complete)
# # summary(ctry_cleftZINB)
# # AIC(ctry_cleftZINB)
# # 
# # # compare NB vs ZINB for each predictor with difference of ~2 points as sig, lower AIC wins
# # AIC(trst_cleftNB, trst_cleftZINB) #NB<ZINB by 4 units --> no zero inflation
# # AIC(prev_cleftNB, prev_cleftZINB) #NB<ZINB by 4 units --> no zero inflation
# # AIC(spec_cleftNB, spec_cleftZINB) #ZINB<NB by 13 units --> zero inflation
# # AIC(ctry_cleftNB, ctry_cleftZINB) #ZINB<NB by 21 units --> zero inflation
# # 
# 
# #looking at univariate and null
# 
# # training status
# # null model with no predictors
# # trst_null <- glm.nb(formula = cleft_impact ~ 1,
#  #                   data = eduimp_complete)
# # Get the rows actually used in the full model
# used_rows <- as.integer(rownames(trst_cleftNB$model))
# 
# # Refit null model on only those rows
# trst_null <- glm.nb(formula = cleft_impact ~ 1,
#                     data = eduimp_complete[used_rows, ],)
# 
# # likelihood ratio test
# lrtest(trst_cleftNB, trst_null) #sig p-val, training status influences impact
# 
# # prev program
# # null model with no predictors
# #prev_null <- glm.nb(formula = cleft_impact ~ 1,
#  #                   data = eduimp_complete)
# # # --- prev model ---
# used_rows_prev <- as.integer(rownames(prev_cleftNB$model))
# prev_null <- glm.nb(formula = cleft_impact ~ 1,
#                      data = eduimp_complete[used_rows_prev, ],)
# 
# lrtest(prev_cleftNB, prev_null) #sig p-val, prev program influences impact
# 
# 
# #specialty
# # null model with no predictors
# #spec_null <- zeroinfl(formula = cleft_impact ~ 1,
#  #                     dist = "negbin",
#   #                    data = eduimp_complete)
# # --- specialty model ---
# used_rows_spec <- as.integer(rownames(spec_cleftNB$model))
# spec_null <- glm.nb(formula = cleft_impact ~ 1,
#                       data = eduimp_complete[used_rows_spec, ])
# 
# 
# 
# # likelihood ratio test
# lrtest(spec_cleftNB, spec_null) #sig p-val, spec influences impact
# 
# # region
# # null model with no predictors
# # ctry_null <- glm.nb(formula = cleft_impact ~ 1,
#   #                    data = eduimp_complete)
# 
# # --- country model ---
# used_rows_ctry <- as.integer(rownames(ctry_cleftNB$model))
# ctry_null <- glm.nb(formula = cleft_impact ~ 1,
#                     data = eduimp_complete[used_rows_ctry, ])
# 
# # likelihood ratio test
# lrtest(ctry_cleftNB, ctry_null) #sig p-val, region influences impact 

# #drop NA country - dealt with otherwise
# eduimp_complete <- eduimp_complete %>%
#   filter(!is.na(country_grp))


# #convert string NA to actual NA in cleft and noncleft impact
# eduimp_complete <- eduimp %>%
#   mutate(cleft_impact = as.numeric(cleft_impact)) %>%
#   mutate(nc_impact = as.numeric(nc_impact))
# 
# # round cleft impact so that it can be treated as a count variable
# eduimp_complete <- eduimp %>%
#   mutate(cleft_impact = round(cleft_impact))
# 
# # treat training_status as binary
# eduimp_complete <- eduimp %>%
#   mutate(training_status = as.factor(training_status))
# 
# #fit datasets for regressions
# eduimp_complete <- eduimp %>%
#   filter(!is.na(cleft_impact) & 
#            !is.na(training_status) & 
#            !is.na(previous_programs) & 
#            !is.na(specialty) & 
#            !is.na(country))

# #########################Check missingness with three key variables (for 7605)
# 
# #missingness of specialty and training status
# sp_tr_mx <- lm(formula=training_status ~ specialty, data=eduimp, family=binomial)
# 
# summary(sp_tr_mx)
# 
# eduimp %>%
#    filter(is.na(specialty)) %>%
#    summary(cleft_patients)
# 
#  # Summarize cleft patients when specialty is NA
#  summary(eduimp$cleft_patients[is.na(eduimp$training_status)])
# 
#  # Mean when specialty is NA
#  mean(eduimp$cleft_patients[is.na(eduimp$training_status)], na.rm = TRUE)
#  mean(eduimp$cleft_patients, na.rm=TRUE)
# 
# 
#  # Table when specialty is NA
#  table(eduimp$cleft_patients[is.na(eduimp$training_status)])
#  
# # #gt summary table
#  eduimp.tabMx <- eduimp_complete %>%
#    tbl_summary(
#      by = training_status,
#      include = cleft_impact,
#      statistic = all_continuous() ~ "{mean} ({sd})",
#      digits = all_continuous() ~ 1
#    ) %>%
#    add_overall(last = TRUE) %>%
#    add_p(test = all_continuous() ~ "oneway.test",
#          test.args = all_continuous() ~ list(var.equal = TRUE))
# 
#  # Save as image
# eduimp.tabMx %>%
#    as_kable_extra(booktabs = TRUE) %>%
#    kable_styling(font_size = 15, latex_options = "HOLD_position") %>%
#    save_kable("eduimp.MxTab.png")
# 
# 
# 
# eduimp %>%
#   tbl_summary(
#     include  = c(country_mx, sp_mx, prevprgm_mx),  # predictors of missingness
#     by       = trstat_mx,                           # is training status missing?
#     statistic = all_categorical() ~ "{n} ({p}%)",
#     label = list(
#       country_mx  ~ "Country",
#       sp_mx       ~ "Specialty",
#       prevprgm_mx  ~ "Previous Program"
#     ),
#     missing = "no"
#   ) %>%
#   add_p() %>%
#   modify_header(label ~ "**Variable**") %>%
#   modify_caption("Missingness Patterns by Training Status Missingness")
# 
# 
# 
# 
# 

# # tidy output
# tidy_nbs <- function(model, predictor_name) {
#   coefs <- summary(model)$coefficients  # no $count needed for glm.nb
#   data.frame(
#     predictor = predictor_name,
#     term = rownames(coefs),
#     IRR = exp(coefs[, "Estimate"]),
#     conf.low = exp(coefs[, "Estimate"] - 1.96 * coefs[, "Std. Error"]),
#     conf.high = exp(coefs[, "Estimate"] + 1.96 * coefs[, "Std. Error"]),
#     p.value = coefs[, "Pr(>|z|)"]
#   )
# }
# 
# # apply to each model
# trst_table  <- tidy_nbs(trst_cleftNB, "training_status")
# prev_table  <- tidy_nbs(prev_cleftNB, "previous_programs")
# spec_table  <- tidy_nbs(spec_cleftNB, "specialty")
# ctry_table <- tidy_nbs(ctry_cleftNB, "region")
# 
# # combine and print
# bind_rows(trst_table, prev_table, spec_table) %>%
#   mutate(p.value = format.pval(p.value, digits=3, eps=0.001)) %>%
#   knitr::kable(digits=3,
#                col.names = c("Predictor", "Term", "IRR", "95% CI Low", "95% CI High", "P-value"),
#                caption = "Negative Binomial Models: Incidence Rate Ratios")



# eduimp.tab2 <- eduimp_complete %>%   ------------> treat as continuous bc how its treated in regressions
#   group_by(specialty_grp) %>%
#   summarise(
#     `Cleft Patients` = paste0(median(cleft_patients, na.rm=TRUE), 
#                               " (", quantile(cleft_patients, 0.25, na.rm=TRUE), 
#                               ", ", quantile(cleft_patients, 0.75, na.rm=TRUE), ")"),
#     `Cleft Benefit` = paste0(round(mean(cleft_benefit, na.rm=TRUE), 1), 
#                              " (", round(sd(cleft_benefit, na.rm=TRUE), 1), ")"),
#     `Cleft Impact` = paste0(median(cleft_impact, na.rm=TRUE), 
#                             " (", quantile(cleft_impact, 0.25, na.rm=TRUE),
#                             ", ", quantile(cleft_impact, 0.75, na.rm=TRUE), ")")
#   )


# refit full model
#full_model <- zeroinfl(cleft_impact ~ training_status + previous_programs + 
#                        specialty_grp,
#                     dist="negbin", data=eduimp_complete)
#summary(full_model)

# check specialty group sizes
#table(eduimp_complete$specialty_grp)

# check mean cleft_impact by specialty group
#eduimp_complete %>%
# group_by(specialty_grp) %>%
#summarise(n = n(),
#         mean = mean(cleft_impact, na.rm=TRUE),
#        zeros = sum(cleft_impact == 0, na.rm=TRUE),
#       prop_zero = mean(cleft_impact == 0, na.rm=TRUE)) ####auxilliary report low cleft values

#relevel spec reference to operative
#eduimp_complete <- eduimp_complete %>%
# mutate(specialty_grp = relevel(specialty_grp, ref="Operative"))

# full_modelNB <- glm.nb(cleft_impact ~ training_status + previous_programs + specialty_grp,
#                        data=eduimp_complete)
# summary(full_modelNB)
# 
# full_modelInt <- zeroinfl(cleft_impact ~ training_status + previous_programs + specialty_grp | 1,
#                        dist="negbin", data=eduimp_complete)
# 
# AIC(full_modelNB, full_model,full_modelInt)
# 
# # full model with ZINB applied to all causes issues due to auxilliary, no ZI treatment
# # gives lower AIC than intercept only ZI treatment therefore this model will be used
# 
# summary(full_modelNB)
# 
# ##table of exponentiated values
# tidy_nbs(full_modelNB, "Full Model") %>%
#   mutate(
#     # clean up term names
#     term = gsub("training_status", "Training Status: ", term),
#     term = gsub("previous_programs", "Previous Programs", term),
#     term = gsub("specialty_grp", "Specialty: ", term),
#     p.value = format.pval(p.value, digits=3, eps=0.001)
#   ) %>%
#   dplyr::select(-predictor) %>%  # drop predictor column since its one model
#   knitr::kable(digits=3,
#                col.names = c("Term", "IRR", "95% CI Low", "95% CI High", "P-value"),
#                caption = "Multivariable Negative Binomial Regression: Incidence Rate Ratios for Cleft Impact") %>%
#   kableExtra::kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
#                             full_width = FALSE,
#                             position = "center") %>%
#   kableExtra::row_spec(0, bold=TRUE) %>%  # bold header row
#   kableExtra::pack_rows("Training Status", 2, 2) %>%  # group rows by predictor
#   kableExtra::pack_rows("Previous Programs", 3, 3) %>%
#   kableExtra::pack_rows("Specialty", 4, 6)



# # # reorder specialties
# # eduimp_complete$specialty_grp <- factor(eduimp_complete$specialty_grp, levels = c(
# #   "Operative",
# #   "Nurses",
# #   "Pre/post Operative",
# #   "Auxiliary Care"
# # ))
# 
# # Modify labels
# var_label(eduimp_complete$country_grp) <- 'Region'
# var_label(eduimp_complete$specialty_grp) <- 'Specialty'
# var_label(eduimp_complete$training_status) <- 'Training status'
# var_label(eduimp_complete$training_remaining) <- 'Years of training remaining' 
# var_label(eduimp_complete$practicing_years) <- 'Years in practice'
# var_label(eduimp_complete$previous_programs) <- 'Previous OS programs'
# 
# #stratified table
# eduimp.tab1 <- CreateTableOne(
#   vars = vars_ordered,
#   factorVars = cat_var,
#   strata = strata,
#   data=eduimp_complete,
#   test=TRUE, #enable testing
#   testApprox=TRUE, #chisq test
#   addOverall=TRUE) #adds total column
# 
# # format table
# eduimp.tab1f <- print(
#   eduimp.tab1, 
#   varLabels=T, 
#   printToggle = F,
#   test=TRUE)  #adds pvals
# 
# eduimp.tab1f <- eduimp.tab1f[, colnames(eduimp.tab1f) != "test"] #drops test column
# 
# #put overall as last column
# col_order <- c(
#   colnames(eduimp.tab1f)[!colnames(eduimp.tab1f) %in% c("Overall", "p")],
#   "Overall",
#   "p"
# )
# eduimp.tab1f <- eduimp.tab1f[, col_order]
# 
# # # Fix trst row label
# # rownames(eduimp.tab1f)[rownames(eduimp.tab1f) == "1"] <- "In-training" ##fix this --> didn't work
# # rownames(eduimp.tab1f)[rownames(eduimp.tab1f) == "2"] <- "Fully qualified"
# 
# 
# # Kable formatting for Tab 1
# kbl(eduimp.tab1f,
#     caption = 'Table 1. Participant Demographics', 
#     booktabs=T, align='cccccc',
#     col.names = c('Operative','Nurses','Pre/post Operative', 'Auxiliary Care', 'Overall', 'P-value'))  %>%
#   # add_indent(3:5) %>%
#   # add_indent(7:8) %>%
#   # row_spec(c(2,6,9:11), background = "#E8E8E8") %>%
#   kable_styling(latex_options = "HOLD_position", font_size = 15) %>%
#   save_kable(file = "eduimp.tab1.png")
#  
## need to reorder table and then adjust indenting --> prev programs at the end, training remaining
## and years in practice after training status
## also remove NA rows on region (or remove cases?)
## ^^ done
# # categorize variables
# cat_var <- c('country_grp', 'specialty_grp', 'training_status')
# cont_var <- c('training_remaining' ,'practicing_years','previous_programs')
# vars_ordered <- c(
#   'country_grp',
#   'training_status',
#   'training_remaining',
#   'practicing_years',
#   'previous_programs'
# )
# strata <- 'specialty_grp'
# 
# 
# # create table 1
# eduimp.tab1 <- eduimp_complete %>%
#   dplyr::select(all_of(vars_ordered), specialty_grp) %>%
#   tbl_summary(
#     by = specialty_grp,
#     type = list(
#         practicing_years ~ "continuous",
#         training_remaining ~ "continuous"
#     ),
#     statistic = list(
#       all_continuous() ~ "{mean} ({sd})",
#       all_categorical() ~ "{n} ({p}%)"
#     ),
#     label = list(
#       country_grp ~ "Region",
#       training_status ~ "Training status",
#       training_remaining ~ "Training remaining (years)",
#       practicing_years ~ "Time in practice (years)",
#       previous_programs ~ "Previous OS programs"
#     ),
#     missing = "no"
#   ) %>%
#   add_overall(last = TRUE) %>%       # overall column at the end
#   add_p(
#     test = list(
#       all_categorical() ~ "chisq.test", #chisq for cat
#       all_continuous() ~ "aov" #anova for cont
#     )
#   ) %>%
#   bold_labels() %>%
#   modify_header(label ~ "**Variable**",
#                 all_stat_cols() ~ "**{level}**  \nN={n} ({style_percent(p)}%)"  # adds N and % to each column
#   ) %>%
#   modify_caption("Table 1. Participant demographics stratified by specialty on NGO programs (N=703)")
# 
# # Save as image
# eduimp.tab1 %>%
#   as_kable_extra(booktabs = TRUE) %>%
#   kable_styling(font_size = 15, latex_options = "HOLD_position") %>%
#   save_kable("eduimp.tab1.png")
# kbl(eduimp.tab2,
#     caption = paste0("Table 2. Cleft impact model by specialty (Mean(SD)) (p=", round(aov_p, 3), ")"),
#     booktabs = TRUE, align = 'cccc',
#     col.names = c("Specialty", 
#                   "Annual Volume", 
#                   "Percent Benefit", 
#                   "Impact Multiplier")) %>%
#   kable_styling(font_size = 15, latex_options = "HOLD_position") %>%
# save_kable("eduimp.tab2.png")
# 
# eduimp.tab5 <- eduimp_complete %>%
#   summarise(
#     `Annual Cleft Volume` = paste0(round(mean(cleft_patients, na.rm=TRUE), 0), 
#                                    " (", round(sd(cleft_patients, na.rm=TRUE), 0), ")"),
#     `Percent Cleft Benefit` = paste0(round(mean(cleft_benefit, na.rm=TRUE), 0), 
#                                      " (", round(sd(cleft_benefit, na.rm=TRUE), 0), ")"),
#     `Cleft Impact Multiplier` = paste0(round(mean(cleft_impact, na.rm=TRUE), 0),
#                                        " (", round(sd(cleft_impact, na.rm=TRUE), 0), ")")
#   )
# 
# gt_tab5 <- eduimp.tab5 %>%
#   gt() %>%
#   tab_header(
#     title = "Table 5. Cleft impact model (N=703; mean (SD))"
#   ) %>%
#   cols_align(align = "center",   columns = everything()) %>%
#   tab_style(
#     style     = cell_text(weight = "bold"),
#     locations = cells_column_labels()
#   ) 
# gtsave(gt_tab5, "eduimp.tab5.png")

# #make text NA actual nas
# eduimp_complete <- eduimp_complete %>%
#   mutate(
#     nc_impact = na_if(nc_impact, "NA"),
#     nc_impact = as.numeric(nc_impact)
#   )
# 
# eduimp.tab6 <- eduimp_complete %>%
#   mutate(across(c(noncleft_patients, noncleft_benefit, nc_impact), as.numeric)) %>% 
#   summarise(
#     `Annual Non-cleft Volume` = paste0(round(mean(noncleft_patients, na.rm=TRUE), 0),
#                                        " (", round(sd(noncleft_patients, na.rm=TRUE), 0), ")"),
#     `Percent Non-cleft Benefit` = paste0(round(mean(noncleft_benefit, na.rm=TRUE), 0), 
#                                          " (", round(sd(noncleft_benefit, na.rm=TRUE), 0), ")"),
#     `Non-cleft Impact Multiplier` = paste0(round(mean(nc_impact, na.rm=TRUE), 0),
#                                            " (", round(sd(nc_impact, na.rm=TRUE), 0), ")")
#   )
# 
# gt_tab6 <- eduimp.tab6 %>%
#   gt() %>%
#   tab_header(
#     title = "Table 6. Non-cleft impact model (N=703; mean (SD))"
#   ) %>%
#   cols_align(align = "center",   columns = everything()) %>%
#   tab_style(
#     style     = cell_text(weight = "bold"),
#     locations = cells_column_labels()
#   ) 
# 
# gtsave(gt_tab6, "eduimp.tab6.png")

