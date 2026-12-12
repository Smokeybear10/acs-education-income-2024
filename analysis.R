# Full survey analysis behind report.Rmd, as a plain script.
# Run after R/build_extract.R: Rscript analysis.R
# Results are left in memory (D, H, G, R2) and saved to results.rds.

suppressPackageStartupMessages({ library(data.table); library(survey) })
options(survey.replicates.mse = TRUE)
data_dir <- "data"

# ==== load-data ====
# ---- Task 1: import, clean and recode ----
hh <- fread(file.path(data_dir, "acs2024_householders.csv.gz"),
            colClasses = list(character = "SERIALNO"))
counts <- fread(file.path(data_dir, "record_counts.csv"))
n_occupied <- nrow(hh)
hh[, educ := factor(fcase(SCHL <= 15, "Less than HS", SCHL <= 17, "HS/GED",
                          SCHL <= 20, "Some college/assoc", SCHL == 21, "Bachelor's",
                          default = "Graduate/prof"),
                    levels = c("HS/GED", "Less than HS", "Some college/assoc",
                               "Bachelor's", "Graduate/prof"))]
hh[, region := factor(REGION, 1:4, c("Northeast", "Midwest", "South", "West"))]
hh[, race := factor(fcase(HISP != 1, "Hispanic", RAC1P == 1, "White", RAC1P == 2, "Black",
                          RAC1P == 6, "Asian", default = "Other/multi"),
                    levels = c("White", "Black", "Hispanic", "Asian", "Other/multi"))]
hh[, sex := factor(SEX, 1:2, c("Male", "Female"))]
occ_code <- suppressWarnings(as.integer(hh$OCCP))
hh[, occ := factor(fcase(is.na(occ_code), "No occupation", occ_code <= 3550, "Mgmt/prof/STEM",
                         occ_code <= 4655, "Service", occ_code <= 5940, "Sales/office",
                         occ_code <= 7640, "Construction/maint",
                         occ_code <= 9760, "Production/transport", default = "Military"),
                   levels = c("Sales/office", "Mgmt/prof/STEM", "Service", "Construction/maint",
                              "Production/transport", "Military", "No occupation"))]
hh[, pos := income > 0]
hh[, logy := ifelse(pos, log(pmax(income, 1)), NA_real_)]
hh[, baplus := as.numeric(educ %in% c("Bachelor's", "Graduate/prof"))]
hh[, imputed := FHINCP == 1 | FSCHLP == 1]
n_under25 <- sum(hh$AGEP < 25)
d25 <- hh[AGEP >= 25]; rm(hh, occ_code); invisible(gc())
prep <- list(n25 = nrow(d25), N25 = sum(as.numeric(d25$WGTP)),
             nonpos = sum(!d25$pos), neg = sum(d25$income < 0), zero = sum(d25$income == 0),
             npos = sum(d25$pos), Npos = sum(as.numeric(d25$WGTP[d25$pos])),
             imp_inc = mean(d25$FHINCP == 1), imp_edu = mean(d25$FSCHLP == 1),
             imp_any = mean(d25$imputed), n_noimp_pos = sum(d25$pos & !d25$imputed))

# ==== design ====
# ---- Task 3: survey design with the 80 successive-difference replicate weights ----
# Strata and PSUs are not released in the PUMS, so variance comes from WGTP1-WGTP80.
# Var(theta_hat) = (4/80) * sum_r (theta_r - theta_hat)^2  (mse = TRUE centres on the
# full-sample estimate). Restricting to householders 25+ before building the design gives the
# same estimates and SEs as subset() on the full design, because every replicate estimate is
# recomputed within the domain; we build it on the 25+ rows only to save memory.
rep_cols <- paste0("WGTP", 1:80)
des25 <- svrepdesign(data = d25[, !rep_cols, with = FALSE], weights = ~WGTP,
                     repweights = as.matrix(d25[, ..rep_cols]),
                     type = "successive-difference", mse = TRUE)
d25[, (rep_cols) := NULL]; invisible(gc())

# ==== descriptives ====
# ---- Task 4: weighted descriptive statistics ----
D <- list()
D$mean   <- svymean(~income, des25, deff = TRUE)
D$q      <- svyquantile(~income, des25, quantiles = c(.25, .5, .75), ci = TRUE)
D$unw    <- c(mean = mean(d25$income), median = median(d25$income), sd = sd(d25$income))
D$srs_se <- sd(d25$income) / sqrt(nrow(d25))
lin <- svydesign(ids = ~1, weights = ~WGTP, data = d25[, .(income, educ, WGTP)])
D$lin_mean <- svymean(~income, lin)
D$lin_educ <- svyby(~income, ~educ, lin, svymean); rm(lin)
D$educ_share <- svymean(~educ, des25)
D$educ_mean  <- svyby(~income, ~educ, des25, svymean, deff = TRUE)
D$educ_med   <- svyby(~income, ~educ, des25, svyquantile, quantiles = 0.5, ci = TRUE,
                      keep.var = TRUE)
D$educ_n      <- table(d25$educ)
D$educ_unw    <- tapply(d25$income, d25$educ, mean)
D$educ_srs_se <- tapply(d25$income, d25$educ, function(x) sd(x) / sqrt(length(x)))
D$reg_mean  <- svyby(~income, ~region, des25, svymean)
D$reg_med   <- svyby(~income, ~region, des25, svyquantile, quantiles = 0.5, ci = TRUE,
                     keep.var = TRUE)
D$reg_ba    <- svyby(~baplus, ~region, des25, svymean)
D$reg_n     <- table(d25$region)
D$er_mean   <- svyby(~income, ~educ + region, des25, svymean)
D$er_med    <- svyby(~income, ~educ + region, des25, svyquantile, quantiles = 0.5, ci = TRUE,
                     keep.var = TRUE)
D$er_n      <- table(d25$educ, d25$region)
D$st_med    <- svyby(~income, ~STATE, des25, svyquantile, quantiles = 0.5, ci = TRUE,
                     keep.var = TRUE)
D$st_ba     <- svyby(~baplus, ~STATE, des25, svymean)
D$imp_educ  <- svyby(~I(as.numeric(FHINCP == 1)), ~educ, des25, svymean)
invisible(gc())

# ==== tests ====
# ---- Task 6: design-based hypothesis tests ----
H <- list()
H$chisq <- svychisq(~educ + region, des25, statistic = "F")        # Rao-Scott F
m_anova <- svyglm(income ~ educ, design = des25)                     # survey ANOVA
H$anova <- regTermTest(m_anova, ~educ, method = "Wald"); rm(m_anova)
pair_test <- function(lo, hi) {
  d <- subset(des25, educ %in% c(lo, hi))
  d <- update(d, hi_grp = as.numeric(educ == hi))
  out <- svyttest(income ~ hi_grp, d); rm(d); invisible(gc()); out
}
H$t_ba_hs   <- suppressWarnings(pair_test("HS/GED", "Bachelor's"))
H$t_grad_ba <- suppressWarnings(pair_test("Bachelor's", "Graduate/prof"))
H$t_hs_lths <- suppressWarnings(pair_test("Less than HS", "HS/GED"))
H$t_sc_hs   <- suppressWarnings(pair_test("HS/GED", "Some college/assoc"))
invisible(gc())

# ==== models ====
# ---- Task 5: survey-weighted regression of log household income ----
dpos <- subset(des25, pos)                    # domain: households with positive income
fml <- list(
  M1 = logy ~ educ,
  M2 = logy ~ educ + AGEP + I(AGEP^2) + race + sex + region,
  M3 = logy ~ educ + AGEP + I(AGEP^2) + race + sex + region + NP,
  M4 = logy ~ educ + AGEP + I(AGEP^2) + race + sex + region + NP + occ)
terms_list <- list(Education = ~educ, Age = ~AGEP + I(AGEP^2), `Race/ethnicity` = ~race,
                   Sex = ~sex, Region = ~region, `Household size` = ~NP, Occupation = ~occ)
fit_summary <- function(f, design) {
  m <- suppressWarnings(svyglm(f, design = design))
  tl <- attr(terms(f), "term.labels")
  keep <- terms_list[sapply(terms_list, function(t) all(all.vars(t) %in% all.vars(f)))]
  wald <- t(sapply(keep, function(t) {
    w <- regTermTest(m, t, method = "Wald"); c(F = w$Ftest, df = w$df, ddf = w$ddf, p = w$p)
  }))
  out <- list(coef = summary(m)$coefficients, df_resid = m$df.residual, wald = wald)
  rm(m); invisible(gc()); out
}
G <- lapply(fml, fit_summary, design = dpos)
# Education x region interaction (advanced item: interaction term)
m_int <- suppressWarnings(svyglm(logy ~ educ * region + AGEP + I(AGEP^2) + race + sex + NP,
                                 design = dpos))
w_int <- regTermTest(m_int, ~educ:region, method = "Wald")
G$inter <- list(coef = summary(m_int)$coefficients,
                wald = c(F = w_int$Ftest, df = w_int$df, ddf = w_int$ddf, p = w_int$p))
rm(m_int); invisible(gc())
# Sensitivity: drop households whose income or householder education was imputed
G$noimp <- list(coef = summary(suppressWarnings(
  svyglm(fml$M3, design = subset(dpos, !imputed))))$coefficients)
rm(dpos); invisible(gc())

# ==== importance ====
# ---- Which factors matter most: drop in weighted R^2 (instructor feedback) ----
# Point estimates of svyglm equal weighted least squares with the full-sample weight, so the
# weighted R^2 of each model and of each model with one block removed is computed with lm().
dp <- d25[pos == TRUE]
wr2 <- function(rhs) {
  m <- lm(reformulate(rhs, "logy"), data = dp, weights = WGTP)
  w <- dp$WGTP; y <- dp$logy
  1 - sum(w * resid(m)^2) / sum(w * (y - weighted.mean(y, w))^2)
}
blocks <- list(Education = "educ", Age = c("AGEP", "I(AGEP^2)"), `Race/ethnicity` = "race",
               Sex = "sex", Region = "region", `Household size` = "NP", Occupation = "occ")
rhs3 <- c("educ", "AGEP", "I(AGEP^2)", "race", "sex", "region", "NP"); rhs4 <- c(rhs3, "occ")
R2 <- list(M1 = wr2("educ"), M2 = wr2(setdiff(rhs3, "NP")), M3 = wr2(rhs3), M4 = wr2(rhs4))
R2$drop3 <- sapply(blocks[-7], function(b) R2$M3 - wr2(setdiff(rhs3, b)))
R2$drop4 <- sapply(blocks, function(b) R2$M4 - wr2(setdiff(rhs4, b)))
R2$alone <- sapply(blocks, function(b) wr2(b))
# residuals of model M3 for diagnostics (weighted random draw of 20,000 households)
m3 <- lm(reformulate(rhs3, "logy"), data = dp, weights = WGTP)
set.seed(4750); idx <- sample(nrow(dp), 20000, prob = dp$WGTP)
DG <- data.table(fit = fitted(m3)[idx], res = resid(m3)[idx], age = dp$AGEP[idx],
                 pres_age = resid(m3)[idx] + coef(m3)["AGEP"] * dp$AGEP[idx] +
                   coef(m3)["I(AGEP^2)"] * dp$AGEP[idx]^2)
rm(m3, dp); invisible(gc())

saveRDS(list(D = D, H = H, G = G, R2 = R2, prep = prep), "results.rds")
