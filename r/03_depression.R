# =============================================================================
# 03_depression.R
# Hypothesis 1: Higher mobile phone dependence (tmd_sum) is associated with
#               greater depressive symptoms (bdi_Sum).
#
# Design note (why this file controls for Program):
#   The sample was stratified by school and academic program. Programs differ
#   in their average depression, phone dependence, sex ratio and age. If we
#   pool everyone and ignore Program, the TMD -> BDI slope mixes two things:
#     (a) the WITHIN-program link (students in the same program), and
#     (b) the BETWEEN-program link (programs with higher average TMD also
#         happen to have higher average BDI).
#   That mix is what produced Simpson's paradox earlier. So the primary model
#   adds Program fixed effects, and STEP 6 splits the slope into its within
#   and between parts to check directly.
#
#   Program is nested in Department (every program belongs to exactly one
#   department), so Program fixed effects already absorb Department. Adding
#   both would make Department perfectly collinear.
#
# How to run:
#   In an .Rmd:
#     source("https://raw.githubusercontent.com/ivanharvard/stat139-final-project/main/load_all.R")
#     run_script("r/03_depression.R")
#   From the terminal:
#     uvr run r/03_depression.R
#
# Order of steps:
#   STEP 0  Packages and data
#   STEP 1  Prepare analysis variables
#   STEP 2  Descriptives (overall and by program)
#   STEP 3  Model A: naive (tmd only)
#   STEP 4  Model B: proposal model (tmd + age + sex), ignores Program
#   STEP 5  Model C: PRIMARY model (tmd + age + sex + Program fixed effects)
#   STEP 6  Simpson's paradox check: within- vs between-program slope
#   STEP 7  Robust inference: cluster-robust SEs by Program
#   STEP 8  Sensitivity: random-intercept mixed model
#   STEP 9  Sensitivity: does the slope differ across programs?
#   STEP 10 Diagnostics and log(BDI + 1) sensitivity
#   STEP 11 Summary table and plots
#   STEP 12 Conclusion: what we found
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0: Packages and data
# -----------------------------------------------------------------------------
# 01_cleaning.R reads the Excel sheets and builds the merged `mobile` data
# frame (1220 students x all scales). We reuse it rather than re-reading.
library(tidyverse)
library(sandwich)      # cluster-robust variance estimators
library(lmtest)        # coeftest() for robust SE tables
library(clubSandwich)  # CR2 small-sample correction (only 19 programs)
library(lme4)          # mixed models
library(lmerTest)      # p-values for lmer

if (!exists("mobile")) source("r/01_cleaning.R")


# -----------------------------------------------------------------------------
# STEP 1: Prepare analysis variables
# -----------------------------------------------------------------------------
# Codes from data/mobile_dependence/data_dictionary.xlsx
program_labels = c(
    "1"  = "Law",                 "2"  = "Administration",
    "3"  = "Economics",           "4"  = "Finance",
    "5"  = "Marketing",           "6"  = "Accounting",
    "7"  = "Bioengineering",      "8"  = "Electrical Eng.",
    "9"  = "Industrial Eng.",     "10" = "Energy Eng.",
    "11" = "Systems Eng.",        "12" = "Medicine",
    "13" = "Physical Therapy",    "14" = "Nursing",
    "15" = "Dentistry",           "16" = "Respiratory Therapy",
    "17" = "Surgical Technology", "18" = "Speech-Language Path.",
    "19" = "Psychology"
)
department_labels = c("1" = "Law", "2" = "Economics",
                      "3" = "Engineering", "4" = "Health")

dep = mobile |>
    transmute(
        Code,
        bdi        = bdi_Sum,   # response: Beck Depression Inventory total
        tmd        = tmd_sum,   # predictor: Test of Mobile Dependence total
        age        = Age,
        sex        = factor(Sex, levels = c(1, 2), labels = c("Male", "Female")),
        program    = factor(program_labels[as.character(Program)],
                            levels = program_labels),
        department = factor(department_labels[as.character(Department)],
                            levels = department_labels)
    ) |>
    # Group-mean centering of TMD within program, used in STEP 6.
    #   tmd_within  = how far a student is from their own program's average
    #   tmd_between = their program's average TMD
    group_by(program) |>
    mutate(
        tmd_between = mean(tmd),
        tmd_within  = tmd - tmd_between
    ) |>
    ungroup()

# Quick checks: no missing values, sample size matches the EDA
stopifnot(nrow(dep) == 1220, !anyNA(dep))

# Confirm Program is nested in Department (each program -> one department)
stopifnot(all(rowSums(table(dep$program, dep$department) > 0) == 1))


# -----------------------------------------------------------------------------
# STEP 2: Descriptives (overall and by program)
# -----------------------------------------------------------------------------
# The by-program table is the key one: if programs differ in mean BDI and
# mean TMD at the same time, Program is a confounder of the pooled slope.
desc_overall = dep |>
    summarise(
        n        = n(),
        bdi_mean = mean(bdi), bdi_sd = sd(bdi), bdi_median = median(bdi),
        tmd_mean = mean(tmd), tmd_sd = sd(tmd),
        age_mean = mean(age),
        pct_female = mean(sex == "Female") * 100
    )

desc_by_program = dep |>
    group_by(department, program) |>
    summarise(
        n          = n(),
        bdi_mean   = mean(bdi),
        tmd_mean   = mean(tmd),
        age_mean   = mean(age),
        pct_female = mean(sex == "Female") * 100,
        # TMD-BDI correlation inside this program only
        r_within   = cor(tmd, bdi),
        .groups = "drop"
    )

desc_overall
desc_by_program

# Correlation between program-level averages: how strongly do programs with
# more phone dependence also have more depression?
cor_program_means = with(desc_by_program, cor(tmd_mean, bdi_mean))
cor_program_means


# -----------------------------------------------------------------------------
# STEP 3: Model A, the naive pooled model
# -----------------------------------------------------------------------------
# bdi = b0 + b1 * tmd + e
# Baseline only. Ignores every covariate and the sampling design.
mod_A = lm(bdi ~ tmd, data = dep)
summary(mod_A)


# -----------------------------------------------------------------------------
# STEP 4: Model B, the model as written in the proposal
# -----------------------------------------------------------------------------
# bdi = b0 + b1 * tmd + b2 * age + b3 * sex + e
# Still pooled over programs, so b1 can be distorted by between-program
# differences. Kept so we can show how much Program changes the estimate.
mod_B = lm(bdi ~ tmd + age + sex, data = dep)
summary(mod_B)


# -----------------------------------------------------------------------------
# STEP 5: Model C, the PRIMARY model (Program fixed effects)
# -----------------------------------------------------------------------------
# bdi = b0 + b1 * tmd + b2 * age + b3 * sex + sum_k g_k * 1[program = k] + e
#
# Each program gets its own intercept, so b1 is estimated only from
# comparisons between students in the SAME program. This respects the
# stratified design and removes between-program confounding.
# H0: b1 = 0   vs   H1: b1 > 0  (one-sided, since H1 is directional)
mod_C = lm(bdi ~ tmd + age + sex + program, data = dep)
summary(mod_C)

# Does Program matter as a block? (nested F-test, Model B vs Model C)
anova(mod_B, mod_C)

# One-sided p-value for b1 > 0 from the classical lm fit
b1_C   = coef(summary(mod_C))["tmd", ]
p1_C   = pt(b1_C["t value"], df = mod_C$df.residual, lower.tail = FALSE)
b1_C
p1_C


# -----------------------------------------------------------------------------
# STEP 6: Simpson's paradox check, within vs between program
# -----------------------------------------------------------------------------
# Split TMD into its two parts and give each its own slope:
#   bdi = b0 + bW * tmd_within + bB * tmd_between + b2 * age + b3 * sex + e
#   bW = within-program slope (equals the Model C slope for tmd)
#   bB = between-program slope (driven by differences in program averages)
# If bW and bB differ a lot, or have opposite signs, the pooled slope in
# Models A/B is misleading. This is the direct Simpson's paradox test.
mod_WB = lm(bdi ~ tmd_within + tmd_between + age + sex, data = dep)
summary(mod_WB)

# Formal test that the within and between slopes are equal (H0: bW = bB).
# Equivalent to asking whether pooling over programs is OK.
car::linearHypothesis(mod_WB, "tmd_within = tmd_between")

# Side-by-side: pooled slope vs within vs between
slope_compare = tibble(
    slope    = c("Pooled (Model B)", "Within program (Model C)",
                 "Between program (program means)"),
    estimate = c(coef(mod_B)["tmd"], coef(mod_C)["tmd"],
                 coef(mod_WB)["tmd_between"])
)
slope_compare


# -----------------------------------------------------------------------------
# STEP 7: Robust inference, cluster-robust SEs by Program
# -----------------------------------------------------------------------------
# Students in the same program may share unmeasured influences, so residuals
# can be correlated within program. BDI is also right-skewed, which can make
# residual variance unequal. Cluster-robust SEs handle both.
# With only 19 clusters the usual CR1 SEs are too small, so we use CR2 with
# Satterthwaite degrees of freedom (Bell-McCaffrey / Pustejovsky-Tipton).
vc_C_CR2 = vcovCR(mod_C, cluster = dep$program, type = "CR2")
robust_C = coef_test(mod_C, vcov = vc_C_CR2, test = "Satterthwaite",
                     coefs = c("tmd", "age", "sexFemale"))
robust_C

# HC3 (heteroskedasticity-robust, no clustering) for comparison
coeftest(mod_C, vcov = vcovHC(mod_C, type = "HC3"))[c("tmd", "age", "sexFemale"), ]

# 95% CI for b1 with CR2 SEs
ci_C_CR2 = conf_int(mod_C, vcov = vc_C_CR2, coefs = "tmd", test = "Satterthwaite")
ci_C_CR2


# -----------------------------------------------------------------------------
# STEP 8: Sensitivity, random-intercept mixed model
# -----------------------------------------------------------------------------
# Alternative way to account for Program: treat program intercepts as random
# draws instead of fixed effects. We include tmd_between so the tmd slope is
# still a within-program slope (otherwise random effects can leak
# between-program confounding back in).
mod_RE = lmer(bdi ~ tmd_within + tmd_between + age + sex + (1 | program),
              data = dep, REML = TRUE)
summary(mod_RE)

# Share of BDI variance that sits between programs (ICC)
vc_RE = as.data.frame(VarCorr(mod_RE))
icc   = vc_RE$vcov[vc_RE$grp == "program"] / sum(vc_RE$vcov)
icc


# -----------------------------------------------------------------------------
# STEP 9: Sensitivity, does the TMD slope differ across programs?
# -----------------------------------------------------------------------------
# Model C assumes one common within-program slope. Here we let each program
# have its own slope and test whether that improves the fit.
mod_C_int = lm(bdi ~ tmd * program + age + sex, data = dep)
anova(mod_C, mod_C_int)

# Per-program slopes (for the plot in STEP 11)
slopes_by_program = dep |>
    group_by(department, program) |>
    group_modify(~ {
        fit = lm(bdi ~ tmd, data = .x)
        ci  = confint(fit)["tmd", ]
        tibble(n = nrow(.x), slope = coef(fit)["tmd"],
               lo = ci[1], hi = ci[2])
    }) |>
    ungroup()
slopes_by_program


# -----------------------------------------------------------------------------
# STEP 10: Diagnostics and log(BDI + 1) sensitivity
# -----------------------------------------------------------------------------
# BDI is a bounded count-like score with many zeros and a long right tail
# (EDA: mean 5.5, median 3). Check the residuals of the primary model.
par(mfrow = c(2, 2))
plot(mod_C)
par(mfrow = c(1, 1))

# Re-fit the primary model on log(BDI + 1). If the sign and significance of
# b1 hold up, the conclusion does not depend on the skew.
mod_C_log = lm(log1p(bdi) ~ tmd + age + sex + program, data = dep)
vc_C_log  = vcovCR(mod_C_log, cluster = dep$program, type = "CR2")
robust_C_log = coef_test(mod_C_log, vcov = vc_C_log, test = "Satterthwaite",
                         coefs = "tmd")
robust_C_log

# Interpretation helper: % change in (BDI + 1) per 10-point TMD increase
pct_per10_log = (exp(10 * coef(mod_C_log)["tmd"]) - 1) * 100
pct_per10_log


# -----------------------------------------------------------------------------
# STEP 11: Summary table and plots
# -----------------------------------------------------------------------------
# One row per model: the tmd slope, its SE, and p-value. For the primary
# model we report CR2 cluster-robust results. Slopes are per 1 TMD point;
# we also show the effect of a 1-SD (~17 points) increase in TMD.
tmd_sd = sd(dep$tmd)

get_row = function(label, est, se, p) {
    tibble(model = label, b_tmd = est, se = se, p_value = p,
           effect_per_1sd_tmd = est * tmd_sd)
}

h1_summary = bind_rows(
    get_row("A: bdi ~ tmd (naive)",
            coef(mod_A)["tmd"], coef(summary(mod_A))["tmd", 2],
            coef(summary(mod_A))["tmd", 4]),
    get_row("B: + age + sex (proposal)",
            coef(mod_B)["tmd"], coef(summary(mod_B))["tmd", 2],
            coef(summary(mod_B))["tmd", 4]),
    get_row("C: + Program FE (PRIMARY, classical SE)",
            coef(mod_C)["tmd"], coef(summary(mod_C))["tmd", 2],
            coef(summary(mod_C))["tmd", 4]),
    get_row("C: + Program FE (PRIMARY, CR2 cluster SE)",
            robust_C$beta[1], robust_C$SE[1], robust_C$p_Satt[1]),
    get_row("RE: random program intercept (within slope)",
            fixef(mod_RE)["tmd_within"],
            coef(summary(mod_RE))["tmd_within", "Std. Error"],
            coef(summary(mod_RE))["tmd_within", "Pr(>|t|)"])
)
h1_summary

# Plot 1: pooled line vs within-program lines (the Simpson's picture)
p_simpson = ggplot(dep, aes(tmd, bdi)) +
    geom_point(aes(colour = department), alpha = 0.25, size = 1) +
    geom_smooth(aes(group = program, colour = department),
                method = "lm", se = FALSE, linewidth = 0.4) +
    geom_smooth(method = "lm", se = FALSE, colour = "black",
                linewidth = 1.1, linetype = "dashed") +
    labs(x = "Mobile phone dependence (TMD total)",
         y = "Depressive symptoms (BDI total)",
         colour = "Department",
         title = "TMD vs BDI: pooled fit (dashed) and within-program fits",
         subtitle = "Thin lines: one per academic program") +
    theme_minimal()
p_simpson

# Plot 2: program means, i.e. the between-program relationship
p_between = ggplot(desc_by_program, aes(tmd_mean, bdi_mean)) +
    geom_point(aes(size = n, colour = department)) +
    geom_smooth(method = "lm", se = FALSE, colour = "grey40") +
    geom_text(aes(label = program), size = 2.6, vjust = -1, check_overlap = TRUE) +
    labs(x = "Program mean TMD", y = "Program mean BDI",
         colour = "Department", size = "n",
         title = "Between-program relationship (program averages)") +
    theme_minimal()
p_between

# Plot 3: per-program slopes with 95% CIs, with the pooled FE slope
p_slopes = ggplot(slopes_by_program,
                  aes(slope, fct_reorder(program, slope), colour = department)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_vline(xintercept = coef(mod_C)["tmd"], linetype = "dashed") +
    geom_pointrange(aes(xmin = lo, xmax = hi)) +
    labs(x = "Slope of BDI on TMD within program (95% CI)", y = NULL,
         colour = "Department",
         title = "Within-program slopes",
         subtitle = "Dashed line: common slope from Model C") +
    theme_minimal()
p_slopes

# Collect everything in one list, like `results` in 02_eda.R
h1_results = list(
    data              = dep,
    desc_overall      = desc_overall,
    desc_by_program   = desc_by_program,
    cor_program_means = cor_program_means,
    models = list(A = mod_A, B = mod_B, C = mod_C, WB = mod_WB,
                  RE = mod_RE, C_interaction = mod_C_int, C_log = mod_C_log),
    robust_C          = robust_C,
    ci_C_CR2          = ci_C_CR2,
    slope_compare     = slope_compare,
    slopes_by_program = slopes_by_program,
    icc               = icc,
    summary           = h1_summary,
    plots = list(simpson = p_simpson, between = p_between, slopes = p_slopes)
)


# -----------------------------------------------------------------------------
# STEP 12: Conclusion, what we found
# -----------------------------------------------------------------------------
# Written summary (numbers from our run on the full cleaned data, n = 1220).
# The printout below rebuilds the key numbers from the fitted models, so it
# stays correct if anything upstream changes.
#
# 1. The raw association is positive. Pooling every student, higher phone
#    dependence goes with more depressive symptoms (Model A slope = 0.059,
#    p < 0.001). Adding age and sex, as in the proposal, barely changes it
#    (Model B slope = 0.053, p < 0.001).
#
# 2. Program is a real confounder. Programs differ a lot in average BDI
#    (0.2 in Finance to 9.3 in Psychology), average TMD (21 to 47) and sex
#    ratio (23% to 90% female). Programs with higher average phone dependence
#    also have higher average depression (r = 0.67 between program means).
#    Program as a block clearly improves the fit (F-test, Model B vs C).
#
# 3. Controlling for Program shrinks the effect by about 40%. Within the
#    same program, the slope falls to 0.032 (Model C). The direction holds,
#    so this is not a full Simpson's reversal, but the pooled model
#    overstates the link.
#
# 4. Most of the pooled association is between programs, not within them.
#    The between-program slope (0.21) is about 7 times the within-program
#    slope (0.03), and we reject that they are equal (p < 0.001). This is
#    exactly the pattern Simpson's paradox warns about: a pooled slope that
#    mostly reflects which program a student is in.
#
# 5. The within-program effect is small. A 1-SD increase in TMD (~17 points)
#    goes with about 0.5 more BDI points, on a scale whose SD is about 7.4.
#
# 6. Whether it is "significant" depends on the standard errors.
#      - Classical, HC3 and the random-intercept model: p ~ 0.014 to 0.016.
#      - CR2 cluster-robust by program: p = 0.24 (95% CI -0.026 to 0.090).
#    The cluster SEs are about twice as large because the slope genuinely
#    varies across programs (heterogeneity F-test p = 0.008): strong and
#    positive in Economics and Accounting, flat or slightly negative in Law
#    and most Health programs. The log(BDI + 1) model agrees with the
#    cluster-robust result (not significant).
#
# 7. Age matters more consistently than phone dependence. Older students
#    report fewer depressive symptoms in every specification, and that
#    survives the cluster-robust SEs. Sex is not significant once age and
#    program are in the model.
#
# Bottom line for Hypothesis 1:
#   There is a positive association between mobile phone dependence and
#   depressive symptoms, but much of it comes from differences between
#   academic programs. Comparing students within the same program, the link
#   is small and only borderline: significant under classical SEs, not
#   significant once we allow for program-level clustering. The evidence is
#   therefore weak-to-moderate support for H1, and the effect is not uniform
#   across programs. These are cross-sectional data, so none of this
#   shows that phone dependence causes depression; the arrow could run
#   either way, or both could reflect something else.
#
# Caveats worth naming in the write-up:
#   - Only 19 programs, so cluster-robust inference has limited precision.
#   - BDI is skewed with many zeros; linear models are a simplification.
#   - Programs were sampled as fixed strata, which is an argument that the
#     classical / HC3 SEs are acceptable and CR2 is conservative. We report
#     both rather than choose the one that gives the answer we like.

h1_conclusion = local({
    p_cr2  = robust_C$p_Satt[1]
    p_hc3  = coeftest(mod_C, vcov = vcovHC(mod_C, type = "HC3"))["tmd", 4]
    p_wb   = car::linearHypothesis(mod_WB, "tmd_within = tmd_between")[2, "Pr(>F)"]
    p_het  = anova(mod_C, mod_C_int)[2, "Pr(>F)"]
    shrink = 1 - coef(mod_C)["tmd"] / coef(mod_B)["tmd"]

    sprintf(paste(
        "HYPOTHESIS 1 CONCLUSION",
        "  Pooled slope (Model B):               %.3f per TMD point",
        "  Within-program slope (Model C):       %.3f  (%.0f%% smaller)",
        "  Between-program slope:                %.3f  (within = between? p = %.2g)",
        "  Effect of +1 SD TMD (within program): %.2f BDI points",
        "  p-value, classical / HC3 SE:          %.3f / %.3f",
        "  p-value, CR2 cluster SE (19 progs):   %.3f",
        "  Slope differs across programs?        p = %.3f",
        "  Verdict: positive but small within-program association;",
        "           weak-to-moderate support for H1, sensitive to SE choice.",
        sep = "\n"),
        coef(mod_B)["tmd"], coef(mod_C)["tmd"], shrink * 100,
        coef(mod_WB)["tmd_between"], p_wb,
        coef(mod_C)["tmd"] * tmd_sd,
        coef(summary(mod_C))["tmd", 4], p_hc3, p_cr2, p_het)
})
cat(h1_conclusion, "\n")

h1_results$conclusion = h1_conclusion
