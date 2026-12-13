

library(haven)
library(dplyr)
library(survey)
library(gtsummary)
library(car)
library(pROC)
library(xfun)
library(flextable)
library(ggplot2)
library(dagitty)






setwd("C:/Users/Fardin/Desktop/USCLAP/R files")


df = data.frame(read_dta("BDPR81FL.dta"))        # Household Member Records


options(survey.lonely.psu = "adjust")          





# 1. LOAD

vars <- c("hv005", "hv021", "hv022", "shbpbg",
          "hv024", "hv025", "hv104", "hv105", "hv106", "hv115", "hv270",
          "wbp16", "wbp19", "wbp24", "wbp25",
          "mbp16", "mbp19", "mbp24", "mbp25",
          "ha40", "hb40")

raw <- read_dta("BDPR81FL.DTA", col_select = all_of(vars))


dim(raw)                                    # 132463 rows







# 2. BUILD VARIABLES


dat <- raw %>%
  mutate(
    wt  = hv005 / 1000000,
    age = as.numeric(hv105),
    sbp = coalesce(as.numeric(wbp24), as.numeric(mbp24)),
    dbp = coalesce(as.numeric(wbp25), as.numeric(mbp25)),
    med = coalesce(as.numeric(wbp19), as.numeric(mbp19)),
    bmi = coalesce(as.numeric(ha40), as.numeric(hb40)) / 100,
    bmi = ifelse(bmi >= 99, NA, bmi),

    # told by a doctor/health worker: only 0/1 valid; "don't know"/missing -> NA
    dx_raw = coalesce(as.numeric(wbp16), as.numeric(mbp16)),
    dx     = ifelse(dx_raw %in% c(0, 1), dx_raw, NA),

    measured  = shbpbg == 1 & !is.na(sbp) & !is.na(dbp) & age >= 18,
    htn       = ifelse(measured, as.integer(sbp >= 140 | dbp >= 90 | med %in% 1), NA),
    htn_nomed = ifelse(measured, as.integer(sbp >= 140 | dbp >= 90), NA),

    # OUTCOME: 1 = unaware (never told), 0 = aware (told)
    undx     = ifelse(htn == 1, as.integer(dx == 0), NA),
    undx_nm  = ifelse(htn_nomed == 1, as.integer(dx == 0), NA),
    undx_lab = factor(undx, levels = c(0, 1), labels = c("Aware", "Unaware")),

    # EXPLANATORY VARIABLES
    age_grp   = cut(age, c(17, 29, 39, 49, 59, Inf),
                    labels = c("18-29", "30-39", "40-49", "50-59", "60+")),
    sex       = factor(as.numeric(hv104), levels = 1:2, labels = c("Male", "Female")),
    residence = factor(as.numeric(hv025), levels = 1:2, labels = c("Urban", "Rural")),
    division  = {d <- droplevels(as_factor(hv024)); levels(d) <- tools::toTitleCase(levels(d)); d},
    wealth    = factor(as.numeric(hv270), levels = 1:5,
                       labels = c("Poorest", "Poorer", "Middle", "Richer", "Richest")),
    education = factor(case_when(as.numeric(hv106) == 0     ~ "No education",
                                 as.numeric(hv106) == 1     ~ "Primary",
                                 as.numeric(hv106) %in% 2:3 ~ "Secondary or higher"),
                       levels = c("No education", "Primary", "Secondary or higher")),
    marital   = factor(case_when(as.numeric(hv115) == 0     ~ "Never married",
                                 as.numeric(hv115) %in% 1:2 ~ "Married/living together",
                                 as.numeric(hv115) %in% 3:5 ~ "Widowed/divorced/separated"),
                       levels = c("Married/living together", "Never married",
                                  "Widowed/divorced/separated")),
    bmi_cat   = factor(case_when(bmi < 18.5 ~ "Underweight",
                                 bmi < 25   ~ "Normal",
                                 bmi >= 25  ~ "Overweight/obese"),
                       levels = c("Normal", "Underweight", "Overweight/obese"))
  )




# 3. MODEL FORMULA AND COMPLETE-CASE FLAG


covs <- c("age_grp", "sex", "residence", "division", "wealth",
          "education", "marital", "bmi_cat")
fml  <- reformulate(covs, response = "undx")
dat$cc <- complete.cases(dat[c("dx", covs)])




# 4. SAMPLE FLOW

flow <- data.frame(
  step = c("All household members", "Adults aged 18+",
           "Adults selected for BP measurement", "Adults with valid BP measurement",
           "Hypertensive adults (BP >=140/90 or on medication)",
           "Complete data (analytic sample)",
           "   Unaware of hypertension", "   Aware of hypertension",
           "Sensitivity: hypertensive by BP reading only"),
  n = c(nrow(dat), sum(dat$age >= 18, na.rm = TRUE),
        sum(dat$age >= 18 & dat$shbpbg == 1, na.rm = TRUE), sum(dat$measured),
        sum(dat$htn == 1, na.rm = TRUE),
        sum(dat$htn %in% 1 & dat$cc),
        sum(dat$htn %in% 1 & dat$cc & dat$undx %in% 1),
        sum(dat$htn %in% 1 & dat$cc & dat$undx %in% 0),
        sum(dat$htn_nomed %in% 1 & dat$cc))
)

flow





# 5. SURVEY DESIGN


adults <- dat %>% filter(measured)
des    <- svydesign(ids = ~hv021, strata = ~hv022, weights = ~wt,
                    data = adults, nest = TRUE)
hdes   <- subset(des, htn == 1 & cc)                 # hypertensive adults, complete data
hdes2  <- subset(des, htn_nomed == 1 & cc)           # sensitivity: BP reading only

svyciprop(~I(htn == 1), des, method = "logit")                       # about 20.5%
svyciprop(~I(undx == 1), subset(des, htn == 1), method = "logit")    # about 45.7%







# 6. THE DAG AND THE ADJUSTMENT SET FOR EACH FACTOR
#    Arrows are assumptions, not results from the data.


g <- dagitty('dag {
  age_grp -> education
  age_grp -> marital
  age_grp -> wealth
  age_grp -> bmi_cat
  age_grp -> unaware
  sex -> education
  sex -> marital
  sex -> bmi_cat
  sex -> unaware
  division -> education
  division -> residence
  division -> wealth
  division -> bmi_cat
  division -> unaware
  education -> marital
  education -> wealth
  education -> bmi_cat
  education -> unaware
  residence -> wealth
  residence -> bmi_cat
  residence -> unaware
  marital -> wealth
  marital -> bmi_cat
  marital -> unaware
  wealth -> bmi_cat
  wealth -> unaware
  bmi_cat -> unaware
  
}')


plot(g)

expos <- setdiff(names(g), c("unaware", "lifestyle"))
get_set <- function(x) {
  st <- adjustmentSets(g, exposure = x, outcome = "unaware",
                       type = "minimal", effect = "total")
  as.character(unlist(st[[1]]))                   # character(0) = adjust for nothing
}
sets <- setNames(lapply(expos, get_set), expos)

sets







# 7. MAIN RESULTS: DAG-ADJUSTED ODDS RATIOS (one survey-weighted model per factor)

dag_or_table <- function(design, outcome) {
  bind_rows(lapply(expos, function(x) {
    adj <- sets[[x]]
    m   <- svyglm(reformulate(c(x, adj), response = outcome),
                  design = design, family = quasibinomial())
    keep <- grep(paste0("^", x), names(coef(m)))
    ci   <- confint(m)[keep, , drop = FALSE]
    p    <- summary(m)$coefficients[keep, "Pr(>|t|)"]
    data.frame(factor = x, term = names(coef(m))[keep],
               adjusted_for = ifelse(length(adj) == 0, "(nothing)", paste(adj, collapse = ", ")),
               AOR = round(exp(coef(m)[keep]), 2),
               lower = round(exp(ci[, 1]), 2), upper = round(exp(ci[, 2]), 2),
               p = signif(p, 2), row.names = NULL)
  }))
}
dag_or <- dag_or_table(hdes, "undx")
dag_or
write.csv(dag_or, "dag_adjusted_or.csv", row.names = FALSE)





# 8. FULL MODEL (all 8 factors together): used for the model checks below



m1 <- svyglm(fml, design = hdes, family = quasibinomial())
summary(m1)
nobs(m1)                                             # 2,903

aor <- function(m) round(exp(cbind(AOR = coef(m), confint(m))), 2)
aor(m1)






# 9. CHECKS: joint tests, interactions, collinearity, AUC, events per parameter


Wald_test = sapply(covs, function(v) regTermTest(m1, as.formula(paste("~", v)))$p)

Wald_test

write.csv(Wald_test, "Wald test.csv", row.names = FALSE)


for (pair in c("age_grp:sex", "residence:wealth", "sex:education")) {
  mi <- svyglm(update(fml, as.formula(paste(". ~ . +", pair))), design = hdes,
               family = quasibinomial())
  cat(pair, "p =", signif(regTermTest(mi, as.formula(paste("~", pair)))$p, 3), "\n")
}


hyp_cc <- adults %>% filter(htn == 1, cc)


vif(glm(fml, data = hyp_cc, family = binomial()))              # adjusted GVIF < 2


auc(roc(m1$y, as.numeric(fitted(m1))))                         # about 0.68



c(events = sum(hyp_cc$undx == 1), parameters = length(coef(m1)) - 1,
  events_per_parameter = round(sum(hyp_cc$undx == 1) / (length(coef(m1)) - 1), 1))





# 10. SENSITIVITY ANALYSIS: hypertension by BP reading only



m2 <- svyglm(update(fml, undx_nm ~ .), design = hdes2, family = quasibinomial())

nobs(m2)                                                       # about 2,306
aor(m2)

svyciprop(~I(undx_nm == 1), hdes2, method = "logit")           # about 56.6%
dag_or_sens <- dag_or_table(hdes2, "undx_nm")                  # DAG-adjusted, BP reading only
dag_or_sens

write.csv(flow, "flow.csv", row.names = FALSE)




