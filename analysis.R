# ============================================================================
# Knowledge, Attitudes and Practices (KAP) regarding deworming of
# school-aged children among caregivers in urban slums of Kampala, Uganda
#
# Analysis script (R)
# Author: Success Kamuhanda
# ----------------------------------------------------------------------------
# WHAT THIS SCRIPT DOES
#   1. Reads the raw survey export (FinalRSTMHData.xlsx)
#   2. Cleans and derives KAP scores and classifications
#   3. Produces descriptive statistics (with 95% CIs) for all KAP domains
#   4. Runs chi-square tests and a multivariable logistic regression
#   5. Writes a de-identified cleaned dataset and all figures to /output
#
# DATA NOTE
#   The raw participant data are NOT distributed with this repository for
#   research-ethics reasons. See README. Point RAW_FILE below at your local
#   copy of the approved dataset to reproduce the analysis.
# ============================================================================

# ---- 0. Packages -----------------------------------------------------------
# install.packages(c("readxl","dplyr","tidyr","ggplot2","broom","scales"))
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(broom)
  library(scales)
})

RAW_FILE <- "data/FinalRSTMHData.xlsx"   # <-- your local path (git-ignored)
OUT_DIR  <- "output"
FIG_DIR  <- file.path(OUT_DIR, "figures")
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- 1. Read --------------------------------------------------------------
raw <- read_excel(RAW_FILE)
N   <- nrow(raw)
message("Rows read: ", N)

# ----------------------------------------------------------------------------
# COLUMN MAPPING  ***CHECK THESE AGAINST YOUR FILE ONCE***
# The analysis referenced columns by position in the original export.
# Open the file, confirm each item below points at the right question,
# and edit the column names/indices here only. Nothing downstream needs
# changing. Using names is safer than numbers if your headers are stable.
# ----------------------------------------------------------------------------
# Helper: convert a Yes/No column to 1/0
yn <- function(x) {
  x <- tolower(trimws(as.character(x)))
  dplyr::case_when(
    startsWith(x, "1") | x == "yes" ~ 1,
    startsWith(x, "2") | x == "no"  ~ 0,
    TRUE ~ NA_real_
  )
}
pick <- function(df, i) df[[i]]   # pick by position; replace with df[["ColName"]] if preferred

# --- Demographics (edit indices to match your file) ---
area      <- raw[[1]]
age       <- suppressWarnings(as.numeric(raw[[5]]))
educ      <- raw[[7]]
income    <- suppressWarnings(as.numeric(raw[[16]]))
female    <- ifelse(raw[[4]] == 1, 1L, 0L)         # female flag
sex       <- ifelse(female == 1, "Female", "Male")
marital   <- raw[[6]]
dist_hf   <- raw[[18]]

# --- Knowledge items (8 scored items) ---
k_cols <- c(24, 25, 26, 27, 29, 38, 44, 52)   # transmission, risks, deworming,
                                              # frequency, free prog, prevention,
                                              # symptoms, school info
k_mat  <- sapply(k_cols, function(i) yn(raw[[i]]))
k_score <- rowSums(k_mat, na.rm = TRUE)
k_pct   <- k_score / length(k_cols) * 100

# --- Attitude items (Likert favourable + dichotomous), 8 items ---
fav <- function(col, favs) as.integer(trimws(as.character(col)) %in% favs)
a_imp   <- fav(raw[[59]], c("Strongly Agree ", "Agree"))
a_trust <- fav(raw[[71]], c("Strongly Trust", "Trust"))
a_conf  <- fav(raw[[76]], c("Very Confident", "Confident"))
a_hcw   <- fav(raw[[77]], c("Strongly Agree", "Agree"))
a_comm  <- yn(raw[[78]])
a_supp  <- yn(raw[[66]])
a_prio  <- yn(raw[[83]])
a_mand  <- yn(raw[[84]])
a_mat   <- cbind(a_imp, a_trust, a_conf, a_hcw, a_comm, a_supp, a_prio, a_mand)
a_score <- rowSums(a_mat, na.rm = TRUE)
a_pct   <- a_score / 8 * 100

# --- Practice items (6 scored) ---
p_cols <- c(85, 88, 92, 93, 94, 95)   # dewormed, follow-up, handwash, shoes,
                                       # latrine, clean water
p_mat   <- sapply(p_cols, function(i) yn(raw[[i]]))
p_score <- rowSums(p_mat, na.rm = TRUE)
p_pct   <- p_score / length(p_cols) * 100

dewormed <- yn(raw[[85]])

# --- Bloom's taxonomy classification ---
bloom <- function(pct, labels) cut(pct, c(-1, 49.9, 79.9, 100), labels = labels)
k_level <- bloom(k_pct, c("Poor","Moderate","Good"))
a_level <- bloom(a_pct, c("Unfavourable","Moderate","Favourable"))
p_level <- bloom(p_pct, c("Poor","Moderate","Good"))

# --- Assemble analytic (de-identified) dataset ---
dat <- tibble(
  area, sex, age, educ, marital, income, dist_hf,
  k_score, k_pct, k_level,
  a_score, a_pct, a_level,
  p_score, p_pct, p_level,
  dewormed
)

# ---- 2. Descriptive statistics with 95% CIs -------------------------------
ci_mean <- function(x) {
  x <- x[!is.na(x)]; m <- mean(x); se <- sd(x)/sqrt(length(x))
  ci <- qt(c(.025,.975), length(x)-1) * se + m
  sprintf("mean=%.1f, SD=%.1f, 95%% CI [%.1f, %.1f]", m, sd(x), ci[1], ci[2])
}
cat("\n--- KAP domain scores ---\n")
cat("Knowledge:", ci_mean(k_pct), "\n")
cat("Attitude :", ci_mean(a_pct), "\n")
cat("Practice :", ci_mean(p_pct), "\n")
cat("Age      :", ci_mean(age),   "\n")

cat("\n--- Deworming coverage overall & by area ---\n")
print(dat %>% group_by(area) %>%
        summarise(n = n(), dewormed = sum(dewormed, na.rm = TRUE),
                  coverage = round(100*mean(dewormed, na.rm = TRUE),1)))
cat("Overall coverage:", round(100*mean(dewormed, na.rm = TRUE),1), "%\n")

# ---- 3. Chi-square tests vs deworming -------------------------------------
chisq_tbl <- function(var, name) {
  t <- table(var, dat$dewormed)
  if (nrow(t) < 2) return(NULL)
  x <- suppressWarnings(chisq.test(t))
  V <- sqrt(as.numeric(x$statistic) / (sum(t) * (min(dim(t)) - 1)))
  data.frame(variable = name, chi2 = round(x$statistic,2),
             df = x$parameter, p = signif(x$p.value,3), cramV = round(V,3),
             row.names = NULL)
}
cat("\n--- Chi-square associations with deworming ---\n")
print(do.call(rbind, list(
  chisq_tbl(educ,    "Education"),
  chisq_tbl(sex,     "Sex"),
  chisq_tbl(marital, "Marital status"),
  chisq_tbl(area,    "Community"),
  chisq_tbl(k_level, "Knowledge level"),
  chisq_tbl(a_level, "Attitude level"),
  chisq_tbl(dist_hf, "Distance to HF")
)))

# ---- 4. Multivariable logistic regression ---------------------------------
z <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
mdat <- dat %>% mutate(
  k_z = z(k_pct), a_z = z(a_pct), age_c = age - mean(age, na.rm = TRUE),
  log_income = log1p(income),
  educ_sec = as.integer(educ == "Secondary School "),
  educ_hi  = as.integer(educ == "Higher Education")
)
fit <- glm(dewormed ~ k_z + a_z + female + age_c + educ_sec + educ_hi +
             log_income, data = mdat, family = binomial)
or <- exp(cbind(OR = coef(fit), confint(fit)))
cat("\n--- Logistic regression (adjusted odds ratios) ---\n")
print(round(or, 2))
cat("\nMcFadden R2:", round(1 - fit$deviance/fit$null.deviance, 3), "\n")

# ---- 5. Figures -----------------------------------------------------------
theme_set(theme_minimal(base_size = 12))
pal <- c("#1A5276","#2980B9","#85C1E9","#E74C3C","#27AE60","#F39C12")

# Fig: KAP score distribution
fig_scores <- tibble(
  Domain = factor(rep(c("Knowledge","Attitudes","Practices"), each = N),
                  levels = c("Knowledge","Attitudes","Practices")),
  Score  = c(k_pct, a_pct, p_pct)
)
ggplot(fig_scores, aes(Domain, Score, fill = Domain)) +
  geom_boxplot(width = .5, alpha = .85, outlier.alpha = .3) +
  scale_fill_manual(values = pal[1:3]) +
  labs(title = "KAP domain scores (N = 271)", y = "Score (%)", x = NULL) +
  theme(legend.position = "none")
ggsave(file.path(FIG_DIR, "fig_kap_scores.png"), width = 7, height = 5, dpi = 180)

# Fig: coverage by community vs WHO 75% target
cov <- dat %>% group_by(area) %>%
  summarise(coverage = 100*mean(dewormed, na.rm = TRUE))
ggplot(cov, aes(reorder(area, coverage), coverage, fill = coverage >= 75)) +
  geom_col(width = .65) +
  geom_hline(yintercept = 75, linetype = "dashed", colour = pal[4], linewidth = 1) +
  scale_fill_manual(values = c(`TRUE` = pal[5], `FALSE` = pal[4]), guide = "none") +
  geom_text(aes(label = sprintf("%.1f%%", coverage)), hjust = -0.1, size = 3.5) +
  coord_flip(ylim = c(0, 100)) +
  labs(title = "12-month deworming coverage by community vs WHO 75% target",
       x = NULL, y = "Coverage (%)")
ggsave(file.path(FIG_DIR, "fig_coverage_by_area.png"), width = 8, height = 5, dpi = 180)

# Fig: logistic regression forest plot
forest <- as.data.frame(or)[-1, ]; forest$var <- rownames(forest)
names(forest)[1:3] <- c("OR","lo","hi")
ggplot(forest, aes(OR, reorder(var, OR))) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(xmin = lo, xmax = hi), colour = pal[1]) +
  scale_x_log10() +
  labs(title = "Adjusted odds ratios for deworming uptake",
       x = "Adjusted OR (95% CI, log scale)", y = NULL)
ggsave(file.path(FIG_DIR, "fig_logistic_forest.png"), width = 8, height = 5, dpi = 180)

# ---- 6. Write the de-identified cleaned dataset ---------------------------
# Contains only derived/coded variables — no names, contacts, or locators.
write.csv(dat, file.path(OUT_DIR, "deworming_kap_cleaned.csv"), row.names = FALSE)
message("\nDone. Cleaned dataset and figures written to /", OUT_DIR)
