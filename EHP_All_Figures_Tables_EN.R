# =============================================================================
# EHP | Dietary vitamin K modifies the MeHg - sNfL association
# One script, executed top to bottom, builds every main and supplementary item
# -----------------------------------------------------------------------------
# Run:    "E:/R-4.4.2/bin/x64/Rscript.exe" "<this file>"
# Input:  D:/EHP/2011-2014select.xlsx and the NHANES files in D:/EHP/nhanes/
# Output: OUT (Section 0), with figures/{png,tif,eps,pdf} and tables/
# Order:  main Figure 1-3, Table 1-2, TOC; supplement Figure S1-S7, Table S1-S2
# Except Figure S1 (flow chart drawn in Word), every display item is computed from source data in this script.
# =============================================================================

# =============================================================================
# Section 0  Global settings
# =============================================================================

ROOT <- "D:/EHP"
OUT  <- "D:/EHP/EHP_Final_Code_20261129_v2"
F_PNG <- file.path(OUT, "figures", "png")
F_TIF <- file.path(OUT, "figures", "tif")
F_EPS <- file.path(OUT, "figures", "eps")
F_PDF <- file.path(OUT, "figures", "pdf")
TAB   <- file.path(OUT, "tables")
for (q in c(F_PNG, F_TIF, F_EPS, F_PDF, TAB)) dir.create(q, recursive = TRUE, showWarnings = FALSE)


PKGS <- c("readxl", "readr", "dplyr", "tidyr", "ggplot2", "rms", "survey",
          "sandwich", "lmtest", "quantreg", "splines", "patchwork",
          "reshape2", "scales", "ggtext", "grid")
suppressPackageStartupMessages(invisible(lapply(PKGS, library, character.only = TRUE)))

DPI <- 300


# =============================================================================
# Section 1  Fonts, theme, statistical symbols, three-line forest panels
# =============================================================================

FONT <- "serif"; BASE <- 14; FS <- 4.0; NAVY <- "black"

# Statistical symbols p / q / beta are italic in headers and subtitles; values are plain text.
STX <- function(x) {
  if (is.null(x) || length(x) == 0) return(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  x <- gsub(">", "&gt;",  x, fixed = TRUE)
  x <- gsub("*", "&ast;", x, fixed = TRUE)
  x <- gsub("p-interaction", "<i>p</i>-interaction", x, fixed = TRUE)
  x <- gsub("p-int", "<i>p</i>-int", x, fixed = TRUE)
  x <- gsub("p for interaction", "<i>p</i> for interaction", x, fixed = TRUE)
  x <- gsub("p value", "<i>p</i> value", x, fixed = TRUE)
  x <- gsub("BH q", "BH <i>q</i>", x, fixed = TRUE)
  x <- gsub("beta", "<i>&beta;</i>", x, fixed = TRUE)
  x
}
HDR <- function(x) paste0("<b>", STX(x), "</b>")

TH <- theme_classic(base_size = BASE, base_family = FONT) +
  theme(text = element_text(colour = "black", family = FONT, size = BASE),
        axis.text = element_text(colour = "black", family = FONT, size = BASE - 1),
        axis.title = element_text(colour = "black", family = FONT, size = BASE),
        plot.subtitle = element_markdown(colour = "black", family = FONT, size = BASE - 1),
        legend.position = "none",
        panel.border = element_blank())

forest_panel <- function(dat, xlab, headers, left_header,
                         lab_frac = 0.42, left_frac = 0.47, col_pos = NULL) {
  n <- nrow(dat)
  dat$y <- n - seq_len(n) + 1
  xmin0 <- min(c(dat$lo, dat$hi, dat$beta, 0), na.rm = TRUE)
  xmax0 <- max(c(dat$lo, dat$hi, dat$beta, 0), na.rm = TRUE)
  pad <- 0.09 * (xmax0 - xmin0)
  xmin <- xmin0 - pad; xmax <- xmax0 + pad
  span <- (xmax - xmin) / left_frac
  xtot <- xmin + span
  xl <- xmin - span * lab_frac
  k <- length(headers)
  avail <- 1 - left_frac - 0.02
  # Column widths follow content length; the beta column is widest
  cw <- switch(as.character(k), "1" = 1, "2" = c(1.9, 1),
               "3" = c(2.4, 1, 1), "4" = c(2.4, 1, 1, 0.9),
               "5" = c(2.4, 1, 1, 0.9, 0.9), rep(1, k))
  cw <- cw / sum(cw)
  cp <- cumsum(cw) - cw / 2
  cs <- xmin + span * (left_frac + 0.02 + avail * cp)
  br <- pretty(c(xmin0, xmax0), 5)
  br <- sort(unique(c(0, br[br >= xmin & br <= xmax])))
  lx <- xl + 0.012 * span
  hj <- ((xmin + (xmax - xmin) / 2) - xl) / (xtot - xl)
  tc <- paste0("t", seq_len(k))
  for (j in seq_len(k)) if (!tc[j] %in% names(dat)) dat[[tc[j]]] <- ""

  # Three rules: top y_top, header separator y_sep, bottom y_bot
  # The 0.00 dashed reference line runs only between y_bot and y_sep
  y_bot <- 0.35
  y_sep <- n + 0.5
  y_top <- n + 1.18

  p <- ggplot(dat, aes(x = beta, y = y)) +
    annotate("segment", x = 0, xend = 0, y = y_bot, yend = y_sep,
             linetype = 2, colour = "black", linewidth = .5) +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = .27,
                   linewidth = .85, colour = NAVY) +
    geom_point(shape = 15, size = 3.0, colour = NAVY) +
    annotate("text", x = lx, y = dat$y, label = as.character(dat$label_y),
             hjust = 0, size = FS + .25, family = FONT, colour = "black") +
    annotate("richtext", x = lx, y = n + 0.85, label = HDR(left_header),
             hjust = 0, size = FS + .25, family = FONT,
             fill = NA, label.colour = NA,
             label.padding = unit(0, "lines"), label.r = unit(0, "lines"),
             colour = "black")
  for (j in seq_len(k)) {
    p <- p + annotate("text", x = cs[j], y = dat$y,
                      label = as.character(dat[[tc[j]]]), hjust = 0.5,
                      size = FS, family = FONT, colour = "black") +
      annotate("richtext", x = cs[j], y = n + 0.85, label = HDR(headers[j]),
               hjust = 0.5, size = FS, family = FONT,
               fill = NA, label.colour = NA,
               label.padding = unit(0, "lines"), label.r = unit(0, "lines"),
               colour = "black")
  }
  p + annotate("segment", x = xl, xend = xtot, y = y_sep, yend = y_sep,
               colour = "black", linewidth = .55) +
    annotate("segment", x = xl, xend = xtot, y = y_top, yend = y_top,
             colour = "black", linewidth = .55) +
    annotate("segment", x = xl, xend = xtot, y = y_bot, yend = y_bot,
             colour = "black", linewidth = .55) +
    scale_y_continuous(breaks = seq_len(n), labels = rep("", n),
                       limits = c(y_bot, n + 1.35), expand = c(0, 0)) +
    scale_x_continuous(breaks = br, labels = sprintf("%.2f", br),
                       limits = c(xl, xtot), expand = c(0, 0)) +
    labs(x = STX(xlab), y = NULL) + TH +
    theme(axis.line = element_blank(), axis.ticks.y = element_blank(),
          axis.text.y = element_blank(),
          axis.title.x = element_markdown(hjust = hj, family = FONT,
                                          size = BASE, colour = "black"))
}

fmt_p <- function(p) if (is.na(p)) "NA" else if (p < 0.001) "<0.001" else sprintf("%.3f", p)
fmt_b <- function(b, lo, hi) sprintf("%.3f (%.3f, %.3f)", b, lo, hi)

RED      <- "black"
AX_MEHG  <- "ln(blood methylmercury)"
AX_SNFL  <- "ln(serum sNfL)"
BETA_LAB <- "beta for ln(sNfL) per 1-unit ln(MeHg) (95% CI)"
num <- function(x) suppressWarnings(as.numeric(as.character(x)))

save_t <- function(x, name) {
  readr::write_csv(x, file.path(TAB, name), na = "NA")
  invisible(NULL)
}
dev_eps <- function(filename, ...) grDevices::cairo_ps(
  filename, ..., family = FONT, onefile = FALSE)
dev_pdf <- function(filename, ...) grDevices::cairo_pdf(
  filename, ..., family = FONT, onefile = FALSE)
save_f <- function(p, stem, w = 11, h = 6) {
  message("[fig] ", stem)
  ggplot2::ggsave(file.path(F_PNG, paste0(stem, ".png")), plot = p, width = w, height = h,
                  dpi = DPI, bg = "white")
  ggplot2::ggsave(file.path(F_TIF, paste0(stem, ".tif")), plot = p, width = w, height = h,
                  dpi = DPI, bg = "white", device = "tiff", compression = "lzw")
  ggplot2::ggsave(file.path(F_PDF, paste0(stem, ".pdf")), plot = p, width = w, height = h,
                  device = dev_pdf, bg = "white")
  ggplot2::ggsave(file.path(F_EPS, paste0(stem, ".eps")), plot = p, width = w, height = h,
                  device = dev_eps, bg = "white")
  invisible(NULL)
}

# Single-panel backup: PNG only
save_png <- function(p, stem, w, h) {
  ggplot2::ggsave(file.path(F_PNG, paste0(stem, ".png")), plot = p,
                  width = w, height = h, dpi = DPI, bg = "white")
  invisible(NULL)
}


# =============================================================================
# Section 2  Source data, derived variables and estimation helpers
#   R log() is the natural logarithm ln; VK always enters as an effect modifier
#   Main analyses use model-based SE; extended/sensitivity analyses use HC3 SE
# =============================================================================

d <- readxl::read_excel(file.path(ROOT, "2011-2014select.xlsx"), sheet = "Sheet1")
stopifnot(nrow(d) == 864L)
NH <- file.path(ROOT, "nhanes")
add <- function(file, v) {
  z <- readr::read_csv(file.path(NH, file), show_col_types = FALSE) %>%
    dplyr::select(SEQN, dplyr::all_of(v)) %>% dplyr::distinct(SEQN, .keep_all = TRUE)
  d <<- dplyr::left_join(d, z, by = "SEQN")
}
add("2013-2014SSSNFL.csv", "WTSSNH2Y")
add("2013-2014DAY1.csv",  "DR1TKCAL")
add("2013-2014DAY2.csv",  "DR2TKCAL")
add("2011-2014.csv",      c("SDMVPSU", "SDMVSTRA"))
stopifnot(nrow(d) == 864L)

d$logSSSNFL <- log(d$SSSNFL)          # R log() = natural logarithm = ln
d$logMeHg   <- log(d$Mercury_methyl)
d$VK50      <- d$Vitamin_K / 50
d$logTHG    <- log(num(d$LBXTHG))
d$logIHG    <- log(num(d$LBXIHG))
d$VK_day1   <- num(d[["Vitamin K (mcg) day1"]])
d$VK_day2   <- num(d[["Vitamin K (mcg) day2"]])
d$VK_2day   <- ifelse(is.na(d$VK_day2), d$VK_day1, (d$VK_day1 + d$VK_day2) / 2)
d$recall2   <- !is.na(d$VK_day2)
d$VK_med    <- as.integer(d$Vitamin_K >= stats::median(d$Vitamin_K, na.rm = TRUE))
d$VKq       <- factor(dplyr::ntile(d$Vitamin_K, 4))
d$VK_q4     <- as.integer(d$VKq == 4)
d$VK_day1b  <- as.integer(d$VK_day1 >= stats::median(d$VK_day1, na.rm = TRUE))
d$VK_2dayb  <- as.integer((d$Gender == 1 & d$VK_2day >= 120) |
                          (d$Gender == 2 & d$VK_2day >=  90))
d$VK_energy <- as.integer(stats::residuals(stats::lm(Vitamin_K ~ DR1TKCAL, data = d)) >= 0)

llod <- 0.12; lloq <- 3.9
d$logMeHg_LLOD <- log(pmax(d$Mercury_methyl, llod / sqrt(2)))
q01 <- stats::quantile(d$Mercury_methyl, .01, na.rm = TRUE)
q99 <- stats::quantile(d$Mercury_methyl, .99, na.rm = TRUE)
d$logMeHg_wins <- log(pmin(pmax(d$Mercury_methyl, q01), q99))
sNfL_p75 <- as.numeric(stats::quantile(d$SSSNFL, .75, na.rm = TRUE))
d$high_sNfL <- as.integer(d$SSSNFL > sNfL_p75)

d$Age_group    <- cut(d$Age, c(20, 45, 80), c("20-44", "45-75"), right = FALSE)
d$BMI_group    <- cut(d$BMI, c(0, 25, 30, Inf), c("<25", "25-30", ">=30"))
d$DMDMARTL_cat <- factor(ifelse(d$DMDMARTL %in% c(1, 6), "married", "other"))
d$Diabetes_cat <- factor(ifelse(d$Diabetes == 1, "yes", "no"))
d$fish_any     <- factor(ifelse(d$fish > 0, "fish>0", "no fish"))
d$energy_hi    <- factor(ifelse(d$DR1TKCAL > stats::median(d$DR1TKCAL, na.rm = TRUE),
                                "high", "low"))
FAC <- c("Gender", "Race", "Education", "Annual.household.income", "ALQ101",
         "Smoking1", "Hypertension", "Physical.activity1", "Vitamin_K_group",
         "BMI_group", "DMDMARTL", "Diabetes", "VKq", "VK_med", "VK_q4",
         "VK_day1b", "VK_2dayb", "VK_energy")
d[FAC] <- lapply(d[FAC], factor)

# Covariate sets.  VK is an EFFECT MODIFIER (interaction term) in every model,
# never a confounder to be "adjusted away".
DEMO  <- c("Age_group", "Gender", "Race", "Education", "DMDMARTL_cat",
           "Annual.household.income")
LIFE  <- c("Smoking1", "ALQ101", "Physical.activity1", "BMI_group")
COMORB <- c("Hypertension", "Diabetes_cat")
M1 <- c(DEMO, LIFE)
M2 <- c(M1, COMORB)
M2_FISH <- c(M2, "fish", "DR1TKCAL")
COV_FULL <- c("Age", "Gender", "Race", "Education", "DMDMARTL",
              "Annual.household.income", "Smoking1", "ALQ101", "BMI",
              "Physical.activity1", "Hypertension", "Diabetes")

# =============================================================================
# 2. Estimation helpers --------------------------------------------------------
# =============================================================================
keep_cov <- function(dat, cov) {
  cov[vapply(cov, function(v) {
    x <- dat[[v]]
    length(unique(stats::na.omit(if (is.factor(x)) as.character(x) else x))) >= 2
  }, logical(1))]
}
fit_glm <- function(formula, dat, family = gaussian(), se = "HC3") {
  m <- stats::glm(formula, data = dat, family = family)
  ct <- if (se == "HC3") lmtest::coeftest(m, vcov. = sandwich::vcovHC(m, type = "HC3"))
        else lmtest::coeftest(m)
  list(m = m, ct = ct, V = if (se == "HC3") sandwich::vcovHC(m, type = "HC3")
                             else stats::vcov(m))
}
# slope() reproduces the ORIGINAL manuscript (ordinary model-based SE).
# All NEW extended analyses use HC3 robust SEs; the distinction is documented.
slope <- function(dat, cov, y = "logSSSNFL", x = "logMeHg", se = "OLS") {
  cov <- keep_cov(dat, cov)
  f <- if (length(cov)) stats::as.formula(paste(y, "~", x, "+", paste(cov, collapse = " + ")))
       else stats::as.formula(paste(y, "~", x))
  fit <- fit_glm(f, dat, se = se); ct <- fit$ct
  b <- unname(ct[x, 1]); s <- unname(ct[x, 2])
  data.frame(beta = b, se = s, lo = b - 1.96 * s, hi = b + 1.96 * s,
             p = unname(ct[x, 4]), n = nrow(stats::model.frame(fit$m)))
}
inter_bin <- function(dat, cov = M2, mod = "Vitamin_K_group",
                      y = "logSSSNFL", x = "logMeHg", se = "HC3") {
  cov <- keep_cov(dat, cov)
  f <- if (length(cov)) stats::as.formula(paste(y, "~", x, "*", mod, "+",
                                                paste(cov, collapse = " + ")))
       else stats::as.formula(paste(y, "~", x, "*", mod))
  fit <- fit_glm(f, dat, se = se); ct <- fit$ct
  it <- grep(paste0("^", x, ":"), rownames(ct), value = TRUE)[1]
  if (is.na(it)) return(data.frame(beta = NA, se = NA, lo = NA, hi = NA, p = NA, n = NA))
  b <- unname(ct[it, 1]); s <- unname(ct[it, 2])
  data.frame(beta = b, se = s, lo = b - 1.96 * s, hi = b + 1.96 * s,
             p = unname(ct[it, 4]), n = nrow(stats::model.frame(fit$m)))
}
inter_cont <- function(dat, cov = M2, se = "HC3") {
  f <- stats::as.formula(paste("logSSSNFL ~ logMeHg * VK50 +",
                               paste(keep_cov(dat, cov), collapse = " + ")))
  fit <- fit_glm(f, dat, se = se); ct <- fit$ct; it <- "logMeHg:VK50"
  b <- unname(ct[it, 1]); s <- unname(ct[it, 2])
  data.frame(beta = b, se = s, lo = b - 1.96 * s, hi = b + 1.96 * s,
             p = unname(ct[it, 4]), n = nrow(stats::model.frame(fit$m)))
}
inter_lrt <- function(dat, cov, mod) {
  cov <- keep_cov(dat, setdiff(cov, mod))
  rhs <- if (length(cov)) paste(" + ", paste(cov, collapse = " + ")) else ""
  m0 <- stats::glm(stats::as.formula(paste("logSSSNFL ~ logMeHg +", mod, rhs)),
                   data = dat, family = gaussian())
  m1 <- stats::glm(stats::as.formula(paste("logSSSNFL ~ logMeHg *", mod, rhs)),
                   data = dat, family = gaussian())
  unname(stats::anova(m0, m1, test = "Chisq")$`Pr(>Chi)`[2])
}
model_frame <- function(cov, se = "HC3") {
  cv <- keep_cov(d, cov)
  f <- if (length(cv)) stats::as.formula(paste("logSSSNFL ~ logMeHg * Vitamin_K_group +",
                                               paste(cv, collapse = " + ")))
       else stats::as.formula("logSSSNFL ~ logMeHg * Vitamin_K_group")
  fit <- fit_glm(f, d, se = se); ct <- fit$ct
  b <- unname(ct["logMeHg", 1]); s <- unname(ct["logMeHg", 2])
  bi <- unname(ct["logMeHg:Vitamin_K_group1", 1]); si <- unname(ct["logMeHg:Vitamin_K_group1", 2])
  list(beta_inad = b, lo_inad = b - 1.96 * s, hi_inad = b + 1.96 * s,
       p_inad = unname(ct["logMeHg", 4]),
       beta_int = bi, lo_int = bi - 1.96 * si, hi_int = bi + 1.96 * si,
       p_int = unname(ct["logMeHg:Vitamin_K_group1", 4]),
       AIC = stats::AIC(fit$m), n = nrow(stats::model.frame(fit$m)))
}

# =============================================================================
# 3. Plain-English subgroup labels (verified against Sheet3 codebook) ----------
# =============================================================================
lab <- function(v, L) {
  key <- paste0(v, "|", L)
  MAP <- c(
    "Gender|1" = "Men", "Gender|2" = "Women",
    "ALQ101|1" = "Alcohol: Yes", "ALQ101|2" = "Alcohol: No",
    "Smoking1|1" = "Smoking: Yes", "Smoking1|2" = "Smoking: No",
    "Hypertension|1" = "Hypertension: Yes", "Hypertension|2" = "Hypertension: No",
    "Physical.activity1|1" = "Physical activity: Low",
    "Physical.activity1|2" = "Physical activity: Moderate",
    "Physical.activity1|3" = "Physical activity: Vigorous",
    "Race|1" = "Race: Mexican American", "Race|2" = "Race: Other Hispanic",
    "Race|3" = "Race: Non-Hispanic White", "Race|4" = "Race: Non-Hispanic Black",
    "Race|5" = "Race: Other",
    "Education|1" = "Education: Below college", "Education|2" = "Education: College graduate",
    "Annual.household.income|1" = "Income: <= $20,000",
    "Annual.household.income|2" = "Income: > $20,000",
    "Age_group|20-44" = "Age: 20-44 years", "Age_group|45-75" = "Age: 45-75 years",
    "BMI_group|<25" = "BMI: <25 kg/m\u00b2", "BMI_group|25-30" = "BMI: 25-29.9 kg/m\u00b2",
    "BMI_group|>=30" = "BMI: \u226530 kg/m\u00b2",
    "Diabetes_cat|yes" = "Diabetes: Yes", "Diabetes_cat|no" = "Diabetes: No",
    "fish_any|fish>0" = "Fish/shellfish: Consumer",
    "fish_any|no fish" = "Fish/shellfish: Non-consumer",
    "energy_hi|low" = "Energy intake: Below median",
    "energy_hi|high" = "Energy intake: Above median")
  if (key %in% names(MAP)) unname(MAP[[key]]) else paste(v, L)
}

# ------------------------------------------------ Subgroup display labels
MODNAME <- c(Age_group = "Age", Gender = "Sex", Race = "Race",
             Education = "Education", Annual.household.income = "Income",
             Smoking1 = "Smoking", ALQ101 = "Alcohol", BMI_group = "BMI",
             Physical.activity1 = "Physical activity",
             Hypertension = "Hypertension", Diabetes_cat = "Diabetes",
             fish_any = "Fish intake", energy_hi = "Energy intake")
# Candidate effect modifiers, shared by Figure S4A and Table S2
mods <- c("Age_group", "Gender", "Race", "Education", "Annual.household.income",
          "Smoking1", "ALQ101", "BMI_group", "Physical.activity1",
          "Hypertension", "Diabetes_cat", "fish_any", "energy_hi")
# Subgroup variables for Figure S4B
three_mods <- c("Age_group", "Gender", "BMI_group", "fish_any", "energy_hi",
                "Hypertension", "Diabetes_cat")


# =============================================================================
# [Main Figure 1] A: main-effect forest; B: VK-stratified RCS dose-response curves
# A: crude rows fit each exposure alone; Model 1/2 rows come from one joint model
# B: rms::ols + rcs(logMeHg, 4) * Vitamin_K_group
# =============================================================================

# Compute the six Figure 1A estimates from source data with model-based SE
coef_row <- function(f, term, label) {
  m <- stats::glm(f, data = d, family = gaussian())
  s <- summary(m)$coefficients[term, ]
  b <- unname(s[1]); se <- unname(s[2])
  data.frame(label_y = label, beta = b, lo = b - 1.96 * se, hi = b + 1.96 * se,
             p = unname(s[4]), stringsAsFactors = FALSE)
}
main_rows <- list()
for (nm in c("Crude", "Model 1", "Model 2")) {
  cov <- switch(nm, Crude = character(), "Model 1" = M1, "Model 2" = M2)
  rhs <- if (length(cov)) paste(" + ", paste(cov, collapse = " + ")) else ""
  if (nm == "Crude") {
    f_m <- stats::as.formula("logSSSNFL ~ logMeHg")
    f_v <- stats::as.formula("logSSSNFL ~ Vitamin_K_group")
  } else {
    f_m <- f_v <- stats::as.formula(paste(
      "logSSSNFL ~ logMeHg + Vitamin_K_group", rhs))
  }
  main_rows[[length(main_rows) + 1L]] <- coef_row(f_m, "logMeHg",
                                                  paste0("ln(MeHg) | ", nm))
  main_rows[[length(main_rows) + 1L]] <- coef_row(f_v, "Vitamin_K_group1",
                                                  paste0("Adequate VK | ", nm))
}
main_eff <- dplyr::bind_rows(main_rows)
main_eff$t1 <- fmt_b(main_eff$beta, main_eff$lo, main_eff$hi)
main_eff$t2 <- vapply(main_eff$p, fmt_p, character(1))

p_me <- forest_panel(main_eff, "beta for ln(sNfL) (95% CI)",
                     headers = c("beta (95% CI)", "p value"),
                     left_header = "Exposure / model", lab_frac = 0.42) +
  ggplot2::theme(
    axis.text.x = element_text(size = 10),
    axis.title.x = ggtext::element_markdown(size = 10))
p_me

### Adjust the x-axis tick breaks
p_me <- p_me +
  ggplot2::scale_x_continuous(
    breaks = c(-0.2, -0.1, 0, 0.1),
    labels = sprintf("%.2f", c(-0.2, -0.1, 0, 0.1)),
    limits = ggplot2::layer_scales(p_me)$x$limits,
    expand = c(0, 0))
p_me

# --- Figure 1B: RCS fit and prediction ---

dd <- rms::datadist(d); options(datadist = "dd")
f_rcs <- stats::as.formula(paste(
  "logSSSNFL ~ rms::rcs(logMeHg, 4) * Vitamin_K_group +", paste(M2, collapse = " + ")))
fit_rcs <- rms::ols(f_rcs, data = d)
an_rcs <- stats::anova(fit_rcs)
p_nl <- unname(an_rcs["TOTAL NONLINEAR", "P"])
pr <- rms::Predict(fit_rcs, logMeHg, Vitamin_K_group, conf.int = .95)
pr_clean <- data.frame(logMeHg = as.numeric(pr$logMeHg), yhat = as.numeric(pr$yhat),
                       lower = as.numeric(pr$lower), upper = as.numeric(pr$upper),
                       Group = ifelse(as.character(pr$Vitamin_K_group) == "0",
                                      "Inadequate VK", "Adequate VK"))


pB <- ggplot2::ggplot(pr_clean, ggplot2::aes(logMeHg, yhat,
                                             linetype = Group, fill = Group)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), alpha = .16, colour = NA) +
  ggplot2::geom_line(linewidth = 0.8, colour = "black") +
  ggplot2::scale_linetype_manual(
    values = c("Inadequate VK" = "dashed", "Adequate VK" = "solid"),
    breaks = c("Inadequate VK", "Adequate VK"), name = NULL) +
  ggplot2::scale_fill_manual(
    values = c("Inadequate VK" = "grey30", "Adequate VK" = "grey55"),
    breaks = c("Inadequate VK", "Adequate VK")) +
  ggplot2::guides(fill = "none") +
  ggplot2::labs(x = AX_MEHG, y = paste0("Adjusted ", AX_SNFL),
                subtitle =NULL ) + TH +
  ggplot2::annotate("richtext", x = Inf, y = Inf,
                    label = sprintf("<i>p</i>-nonlinear = %.3f", p_nl),
                    hjust = 2.02, vjust = 4.4, size = 5, family = FONT,
                    colour = "black", fill = NA, label.colour = NA,
                    label.padding = ggplot2::unit(0, "lines")) +
  ggplot2::theme(
    plot.subtitle = ggtext::element_markdown(family = FONT, size = BASE - 1, colour = "black"),
    legend.position = c(0.03, 0.97), legend.justification = c(0, 1),
    legend.title = ggplot2::element_blank(),
    legend.margin = ggplot2::margin(2, 2, 2, 2),
    legend.background = ggplot2::element_rect(fill = "white", colour = NA))
pB

pA1 <- p_me + ggplot2::labs(title = "A",
                            subtitle = NULL)
pB1 <- pB   + ggplot2::labs(title = "B",
                            subtitle = NULL)
p_f1 <- (pA1 | pB1) + patchwork::plot_annotation(
  theme = ggplot2::theme(plot.title = ggplot2::element_text(
    size = 16, face = "bold", colour = "black", family = FONT)))
p_f1

save_f(p_f1, "Figure1", 16, 6.2)

save_png(p_me, "Figure1A_MainEffects", 10.5, 5.6)
save_png(pB,   "Figure1B_RCS",          9.5, 5.4)
save_t(main_eff[, c("label_y", "beta", "lo", "hi", "p")], "T23_Main_Effects_Table3.csv")


# =============================================================================
# [Main Figure 2] 14-row forest: VK strata, interaction, quartiles, continuous VK
# Inadequate/Adequate rows: slopes fitted separately within each VK group
# All rows: ln(MeHg) main term of the full-sample interaction model (= inadequate slope)
# p-int: likelihood-ratio test of the product term; Q1-Q4 and continuous VK are extensions
# =============================================================================

# ------------------------------------------------ Three covariate sets
# Crude: unadjusted
# Model 1: Age, Sex, Race, Education, Marital status, Annual household income,
#          Alcohol consumption, Smoking status, Physical activity, BMI
# Model 2: Model 1 + Hypertension + Diabetes
cov_crude <- ""
cov_m1 <- paste(
  "Age_group + Gender + Race + Education + DMDMARTL_cat +",
  "Annual.household.income + ALQ101 + Smoking1 +",
  "Physical.activity1 + BMI_group")
cov_m2 <- paste(cov_m1, "+ Hypertension + Diabetes_cat")
cov_fish <- paste(cov_m2, "+ fish")
cov_cont <- paste(
  "Age + Gender + Race + Education + DMDMARTL +",
  "Annual.household.income + ALQ101 + Smoking1 +",
  "Physical.activity1 + BMI + Hypertension + Diabetes")

models <- data.frame(
  Model = c("Crude", "Model 1", "Model 2"),
  cov   = c(cov_crude, cov_m1, cov_m2),
  stringsAsFactors = FALSE)

# ------------------------------------------------ Stratified slope estimator
fit_slope <- function(sub_data, cov, interaction = FALSE) {
  rhs <- if (interaction) "logMeHg * Vitamin_K_group" else "logMeHg"
  f <- if (nzchar(cov)) as.formula(paste("logSSSNFL ~", rhs, "+", cov))
  else as.formula(paste("logSSSNFL ~", rhs))
  m <- glm(f, data = sub_data, family = gaussian())
  s <- summary(m)$coefficients["logMeHg", ]
  b <- unname(s[1]); se <- unname(s[2])
  data.frame(beta = b, lo = b - 1.96 * se, hi = b + 1.96 * se,
             p = unname(s[4]), n = nrow(model.frame(m)))
}

# p-interaction from a likelihood-ratio test
fit_pint <- function(cov) {
  rhs <- if (nzchar(cov)) paste(" + ", cov) else ""
  m0 <- glm(as.formula(paste("logSSSNFL ~ logMeHg + Vitamin_K_group", rhs)),
            data = d, family = gaussian())
  m1 <- glm(as.formula(paste("logSSSNFL ~ logMeHg * Vitamin_K_group", rhs)),
            data = d, family = gaussian())
  unname(anova(m0, m1, test = "Chisq")$`Pr(>Chi)`[2])
}

# Interaction coefficient estimator
fit_int <- function(cov, sub = d) {
  rhs <- if (nzchar(cov)) paste(" + ", cov) else ""
  f <- as.formula(paste("logSSSNFL ~ logMeHg * Vitamin_K_group", rhs))
  m <- glm(f, data = sub, family = gaussian())
  s <- summary(m)$coefficients["logMeHg:Vitamin_K_group1", ]
  b <- unname(s[1]); se <- unname(s[2])
  data.frame(beta = b, lo = b - 1.96 * se, hi = b + 1.96 * se,
             p = unname(s[4]), n = nrow(model.frame(m)))
}

# -------------------------------------------- Nine rows from three model sets
rows <- list()
for (i in 1:nrow(models)) {
  mod <- models$Model[i]; cov <- models$cov[i]
  pi <- fit_pint(cov)
  
  # Inadequate / Adequate: stratified models
  for (g in c("0", "1")) {
    sub_data <- d[d$Vitamin_K_group == g, ]
    e <- fit_slope(sub_data, cov)
    rows[[length(rows) + 1]] <- data.frame(
      Model = mod,
      Stratum = ifelse(g == "0", "Inadequate VK", "Adequate VK"),
      beta = e$beta, lo = e$lo, hi = e$hi, p = e$p, n = e$n,
      p_interaction = NA_real_)
  }
  # "All": ln(MeHg) main term of the interaction model (All rows of Figure 2)
  e <- fit_slope(d, cov, interaction = TRUE)
  rows[[length(rows) + 1]] <- data.frame(
    Model = mod, Stratum = "All (main term of interaction model)",
    beta = e$beta, lo = e$lo, hi = e$hi, p = e$p, n = e$n,
    p_interaction = pi)
}
core <- dplyr::bind_rows(rows)

# -------------------------------- Extension rows: VK quartiles + continuous VK
extra <- list()
for (q in 1:4) {
  e <- fit_slope(d[d$VKq == q, ], cov_m2)
  extra[[length(extra) + 1]] <- data.frame(
    Model = "Model 2", Stratum = paste0("Vitamin K quartile Q", q),
    beta = e$beta, lo = e$lo, hi = e$hi, p = e$p, n = e$n,
    p_interaction = NA_real_)
}
# Continuous VK: interaction per 50 μg/day
mc <- glm(as.formula(paste("logSSSNFL ~ logMeHg * VK50 +", cov_m2)),
          data = d, family = gaussian())
sc <- summary(mc)$coefficients["logMeHg:VK50", ]
bc <- unname(sc[1]); sec <- unname(sc[2])
extra[[length(extra) + 1]] <- data.frame(
  Model = "Model 2", Stratum = "Continuous VK, per 50 \u03bcg/day (interaction)",
  beta = bc, lo = bc - 1.96 * sec, hi = bc + 1.96 * sec,
  p = unname(sc[4]), n = nrow(model.frame(mc)), p_interaction = unname(sc[4]))

plot_dat <- bind_rows(core, extra)
plot_dat$label_y <- paste0(plot_dat$Model, "  |  ", plot_dat$Stratum)
save_t(plot_dat, "Fig07_plot_data.csv")

plot_dat$t1 <- fmt_b(plot_dat$beta, plot_dat$lo, plot_dat$hi)
plot_dat$t2 <- vapply(plot_dat$p, fmt_p, character(1))
plot_dat$t3 <- ifelse(is.na(plot_dat$p_interaction), "",
                      vapply(plot_dat$p_interaction, fmt_p, character(1)))

p <- forest_panel(plot_dat, "beta for ln(sNfL) per 1-unit ln(MeHg) (95% CI)",
                  headers = c("beta (95% CI)", "p value", "p-int"),
                  left_header = "Model / vitamin K stratum", 
                  lab_frac = 0.80) +
  ggplot2::theme(
    axis.text.x = element_text(size = 10),
    axis.title.x = ggtext::element_markdown(size = 10)
  )
p

save_f(p, "Figure2", 9.44, 5.11)
# Slope trend test across VK quartiles
tr_mod <- stats::glm(stats::as.formula(paste(
  "logSSSNFL ~ logMeHg * as.numeric(VKq) +", paste(M2, collapse = " + "))),
  data = d, family = gaussian())
p_trend <- unname(lmtest::coeftest(tr_mod,
  vcov. = sandwich::vcovHC(tr_mod, type = "HC3"))["logMeHg:as.numeric(VKq)", 4])
save_t(data.frame(Term = "p for trend of MeHg slope across VK quartiles", P = p_trend),
       "T05b_VK_Trend_And_Interaction.csv")


# =============================================================================
# [Main Figure 3] A: Johnson-Neyman threshold; B: P90:P10 predicted sNfL ratio
# Both panels share the continuous interaction model mc (HC3 covariance)
# =============================================================================

fc <- stats::as.formula(paste("logSSSNFL ~ logMeHg * VK50 +",
                              paste(M2, collapse = " + ")))
mc <- stats::glm(fc, data = d, family = gaussian())
Vc <- sandwich::vcovHC(mc, type = "HC3"); bc <- stats::coef(mc)
kk <- "logMeHg"; kki <- "logMeHg:VK50"
wgrid <- seq(min(d$VK50, na.rm = TRUE), stats::quantile(d$VK50, .99, na.rm = TRUE),
             length.out = 400)
beta_w <- bc[kk] + bc[kki] * wgrid
se_w <- sqrt(Vc[kk, kk] + 2 * wgrid * Vc[kk, kki] + wgrid^2 * Vc[kki, kki])
lo_w <- beta_w - 1.96 * se_w; hi_w <- beta_w + 1.96 * se_w
vk_axis <- wgrid * 50
zero_vk <- -bc[kk] / bc[kki] * 50
null_region <- vk_axis[lo_w <= 0 & hi_w >= 0]
save_t(data.frame(
  Item = c("VK where the MeHg slope equals 0 (\u03bcg/day)",
           "VK range where slope 95% CI includes 0 (\u03bcg/day)",
           "Participants above the lower bound, n (%)",
           "VK at 99th percentile (\u03bcg/day)"),
  Value = c(sprintf("%.1f", zero_vk),
            if (length(null_region)) sprintf("%.1f - %.1f", min(null_region), max(null_region)) else "none",
            if (length(null_region)) sprintf("%d (%.1f%%)", sum(d$Vitamin_K >= min(null_region)),
                                             100 * mean(d$Vitamin_K >= min(null_region))) else "NA",
            sprintf("%.1f", stats::quantile(d$Vitamin_K, .99, na.rm = TRUE)))),
  "T08_JohnsonNeyman_Threshold.csv")
jn_df <- data.frame(VK = vk_axis, beta = beta_w, lo = lo_w, hi = hi_w)
# ============================================================
# [Table] Johnson-Neyman curve data: T08b_JN_Curve_Data.csv
# ============================================================
save_t(jn_df, "T08b_JN_Curve_Data.csv")

p_jn <- ggplot2::ggplot(jn_df, ggplot2::aes(VK, beta)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = NAVY, alpha = .18) +
  ggplot2::geom_line(colour = NAVY, linewidth = 1.15) +
  ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "black") +
  ggplot2::geom_vline(xintercept = zero_vk, linetype = 3, colour = RED) +
  ggplot2::geom_rug(data = d, ggplot2::aes(x = Vitamin_K), inherit.aes = FALSE,
                    alpha = .25, sides = "b", colour = "black") +
  ggplot2::annotate("text", x = zero_vk, y = max(hi_w), hjust = -0.05, vjust = 1,
                    label = sprintf("slope = 0 at %.0f \u03bcg/day", zero_vk),
                    size = 4.4, family = FONT, colour = "black") +
  ggplot2::coord_cartesian(xlim = c(0, stats::quantile(d$Vitamin_K, .99, na.rm = TRUE))) +
  ggplot2::labs(x = "Dietary vitamin K (\u03bcg/day)", y = "MeHg slope on ln(sNfL) (95% CI)",
                subtitle = "Johnson-Neyman: continuous VK, not a dichotomised exposure") + TH

# --- Figure 3B: P90 vs P10 sNfL ratio ---

x10 <- as.numeric(stats::quantile(d$logMeHg, .10))
x90 <- as.numeric(stats::quantile(d$logMeHg, .90))
vks <- as.numeric(stats::quantile(d$Vitamin_K, c(.10, .25, .50, .75, .90)))
grid_template <- function(x, w) {
  z <- as.data.frame(d[1, , drop = FALSE])
  z$logMeHg <- x; z$VK50 <- w; z$logSSSNFL <- 0
  for (v in M2) z[[v]] <- if (is.factor(d[[v]]))
    factor(levels(d[[v]])[1], levels = levels(d[[v]]))
    else stats::median(d[[v]], na.rm = TRUE)
  z
}
pred_rows <- list()
for (vk in vks) {
  nd <- rbind(grid_template(x10, vk / 50), grid_template(x90, vk / 50))
  X <- stats::model.matrix(stats::delete.response(stats::terms(mc)), data = nd)
  L <- X[2, ] - X[1, ]
  dif <- as.numeric(L %*% bc); se <- sqrt(as.numeric(t(L) %*% Vc %*% L))
  pred_rows[[length(pred_rows) + 1L]] <- data.frame(
    VK = vk, ln_ratio = dif, ratio = exp(dif), lo = exp(dif - 1.96 * se),
    hi = exp(dif + 1.96 * se), p = 2 * stats::pnorm(-abs(dif / se)))
}
pred_tab <- dplyr::bind_rows(pred_rows)
# ============================================================
# [Table] P90:P10 predicted sNfL ratio: T11_Predicted_sNfL_Ratio.csv
# ============================================================
save_t(pred_tab, "T11_Predicted_sNfL_Ratio.csv")

p_pred <- ggplot2::ggplot(pred_tab, ggplot2::aes(VK, ratio)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = NAVY, alpha = .17) +
  ggplot2::geom_line(colour = NAVY, linewidth = 1.15) +
  ggplot2::geom_point(size = 3) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", ratio)), vjust = -1.1,
                     size = 4.2, family = FONT, colour = "black") +
  ggplot2::geom_hline(yintercept = 1, linetype = 2, colour = "black") +
  ggplot2::labs(x = "Dietary vitamin K (\u03bcg/day)",
                y = "sNfL ratio, MeHg P90 vs P10 (95% CI)",
  ) +
  TH + ggplot2::theme(legend.position = "none")

pA4 <- p_jn + ggplot2::labs(
  title = "A", 
  subtitle = NULL)
pB4 <- p_pred + ggplot2::labs(
  title = "B", 
  subtitle = NULL)
p_f4 <- (pA4 | pB4) + patchwork::plot_annotation(
  theme = ggplot2::theme(plot.title = ggplot2::element_text(
    size = 16, face = "bold", colour = "black", family = FONT)))
p_f4

save_f(p_f4, "Figure3", 12.5, 5.21)
save_png(p_jn,   "Figure3A_JohnsonNeyman", 9.5, 5.4)
save_png(p_pred, "Figure3B_PredictedRatio", 9.5, 5.4)


# =============================================================================
# [Main Table 1 / Table 2] Descriptive statistics
# Every cell is computed directly from d and written to source-data CSV
# =============================================================================

gm1  <- function(x) exp(mean(log(x[is.finite(x) & x > 0]), na.rm = TRUE))
gsd1 <- function(x) exp(stats::sd(log(x[is.finite(x) & x > 0]), na.rm = TRUE))
p_group <- function(g, x) {
  z <- log(x[is.finite(x) & x > 0]); g <- factor(g[is.finite(x) & x > 0])
  if (nlevels(g) < 2) return(NA_real_)
  if (nlevels(g) == 2) stats::t.test(z ~ g)$p.value
  else unname(summary(stats::aov(z ~ g))[[1]]["g", "Pr(>F)"])
}
t1_vars <- list(
  Age = "Age_group", Sex = "Gender", Race = "Race", Education = "Education",
  `Marital status` = "DMDMARTL_cat", `Annual household income` = "Annual.household.income",
  `Smoking status` = "Smoking1", `Alcohol consumption` = "ALQ101", BMI = "BMI_group",
  `Physical activity` = "Physical.activity1", Hypertension = "Hypertension",
  Diabetes = "Diabetes_cat", `Dietary vitamin K` = "Vitamin_K_group")
t1 <- list()
t1[[length(t1) + 1L]] <- data.frame(
  Variable = "Total", Level = "",
  n_pct = sprintf("%d (%.1f)", nrow(d), 100),
  sNfL_mean_sd = sprintf("%.2f (%.2f)", mean(d$SSSNFL), stats::sd(d$SSSNFL)),
  sNfL_GM_GSD = sprintf("%.2f (%.2f)", gm1(d$SSSNFL), gsd1(d$SSSNFL)),
  p_sNfL = "",
  MeHg_mean_sd = sprintf("%.2f (%.2f)", mean(d$Mercury_methyl), stats::sd(d$Mercury_methyl)),
  MeHg_GM_GSD = sprintf("%.2f (%.2f)", gm1(d$Mercury_methyl), gsd1(d$Mercury_methyl)),
  p_MeHg = "")
for (nm in names(t1_vars)) {
  v <- t1_vars[[nm]]; g <- as.character(d[[v]])
  for (L in unique(g)) {
    s <- d[g == L, ]
    t1[[length(t1) + 1L]] <- data.frame(
      Variable = if (L == unique(g)[1]) nm else "", Level = L,
      n_pct = sprintf("%d (%.1f)", nrow(s), 100 * nrow(s) / nrow(d)),
      sNfL_mean_sd = sprintf("%.2f (%.2f)", mean(s$SSSNFL), stats::sd(s$SSSNFL)),
      sNfL_GM_GSD = sprintf("%.2f (%.2f)", gm1(s$SSSNFL), gsd1(s$SSSNFL)),
      p_sNfL = if (L == unique(g)[1]) sprintf("%.3f", p_group(d[[v]], d$SSSNFL)) else "",
      MeHg_mean_sd = sprintf("%.2f (%.2f)", mean(s$Mercury_methyl), stats::sd(s$Mercury_methyl)),
      MeHg_GM_GSD = sprintf("%.2f (%.2f)", gm1(s$Mercury_methyl), gsd1(s$Mercury_methyl)),
      p_MeHg = if (L == unique(g)[1]) sprintf("%.3f", p_group(d[[v]], d$Mercury_methyl)) else "")
  }
}
save_t(dplyr::bind_rows(t1), "T01_Table1_SourceData.csv")
t2_x <- list("sNfL (pg/ml)" = d$SSSNFL, "MeHg (ug/L)" = d$Mercury_methyl,
             "ln(sNfL)" = d$logSSSNFL, "ln(MeHg)" = d$logMeHg,
             "vitamin K (ug/d)" = d$Vitamin_K)
t2 <- dplyr::bind_rows(lapply(names(t2_x), function(nm) {
  x <- t2_x[[nm]]; q <- stats::quantile(x, c(.05, .25, .50, .75, .95), na.rm = TRUE)
  data.frame(Variable = nm,
             Mean_SD = sprintf("%.2f (%.2f)", mean(x, na.rm = TRUE), stats::sd(x, na.rm = TRUE)),
             P5 = round(q[1], 2), P25 = round(q[2], 2), P50 = round(q[3], 2),
             P75 = round(q[4], 2), P95 = round(q[5], 2))
}))
save_t(t2, "T02_Table2_SourceData.csv")

# =============================================================================
# [TOC graphic] 3.25 in x 1.75 in graphical abstract
# Values from the Model 2 stratified slopes of Figure 2
# =============================================================================

toc_dat <- plot_dat[plot_dat$Model == "Model 2" &
                      plot_dat$Stratum %in% c("Inadequate VK", "Adequate VK"),
                    c("Stratum", "beta", "lo", "hi")]
toc_dat$Group <- factor(toc_dat$Stratum, levels = c("Inadequate VK", "Adequate VK"))
toc_dat$lab_y <- ifelse(toc_dat$beta >= 0, toc_dat$hi + 0.012, toc_dat$lo - 0.012)
p_toc <- ggplot2::ggplot(toc_dat, ggplot2::aes(Group, beta)) +
  ggplot2::geom_hline(yintercept = 0, colour = "black", linewidth = .5) +
  ggplot2::geom_col(width = .52, fill = c("black", "grey72"), colour = "black") +
  ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = .16, linewidth = .6) +
  ggplot2::geom_text(ggplot2::aes(y = lab_y, label = sprintf("%.3f", beta)),
                     size = 3.1, family = FONT, colour = "black") +
  ggplot2::scale_y_continuous(limits = c(min(toc_dat$lo) - 0.04,
                                         max(toc_dat$hi) + 0.05)) +
  ggplot2::labs(x = NULL, y = "MeHg slope on ln(sNfL)",
                title = "Vitamin K attenuates the MeHg - sNfL link") +
  ggplot2::theme_classic(base_size = 9, base_family = FONT) +
  ggplot2::theme(plot.title = ggplot2::element_text(size = 8, face = "bold"),
                 axis.title.y = ggplot2::element_text(size = 8),
                 axis.text = ggplot2::element_text(size = 8))
save_f(p_toc, "TOC", 3.25, 1.75)


# =============================================================================
# [Supplementary Figure S1] Participant flow chart
# Drawn in Word, not by R; analytic sample n = 864, of whom 779 had two valid 24-h recalls
# =============================================================================


# =============================================================================
# [Supplementary Figure S2] A: two-day recall subgroup; B: adequate VK effect at high MeHg
# A: direct fit on d[d$recall2, ]; p-int from a likelihood-ratio test
# B: HC3 robust SE with continuous covariates
# =============================================================================

dd2 <- d[d$recall2, ]
two_day <- list()
for (nm in c("Crude", "Model 1", "Model 2")) {
  cov <- switch(nm, Crude = character(), "Model 1" = M1, "Model 2" = M2)
  rhs <- if (length(cov)) paste(" + ", paste(cov, collapse = " + ")) else ""
  f0 <- stats::as.formula(paste("logSSSNFL ~ logMeHg + Vitamin_K_group", rhs))
  f1 <- stats::as.formula(paste("logSSSNFL ~ logMeHg * Vitamin_K_group", rhs))
  pint <- unname(stats::anova(stats::glm(f0, data = dd2), stats::glm(f1, data = dd2),
                              test = "Chisq")$`Pr(>Chi)`[2])
  f <- stats::as.formula(paste("logSSSNFL ~ logMeHg", rhs))
  for (g in c("0", "1")) {
    m <- stats::glm(f, data = dd2[as.character(dd2$Vitamin_K_group) == g, ],
                    family = gaussian())
    s <- summary(m)$coefficients["logMeHg", ]
    b <- unname(s[1]); se <- unname(s[2])
    two_day[[length(two_day) + 1L]] <- data.frame(
      label_y = paste0(nm, " | ", ifelse(g == "0", "Inadequate VK", "Adequate VK")),
      beta = b, lo = b - 1.96 * se, hi = b + 1.96 * se, p = unname(s[4]),
      p_interaction = if (g == "0") pint else NA_real_)
  }
}
two_day <- dplyr::bind_rows(two_day)
two_day$t1 <- fmt_b(two_day$beta, two_day$lo, two_day$hi)
# p values reported to three decimal places
two_day$t2 <- sprintf("%.3f", two_day$p)
two_day$t3 <- ifelse(is.na(two_day$p_interaction), "",
                     vapply(two_day$p_interaction, fmt_p, character(1)))
save_t(two_day[, c("label_y", "beta", "lo", "hi", "p", "p_interaction")],
       "T24_TwoDayRecall_TableS1.csv")

p_td <- forest_panel(two_day,
                     "beta for ln(sNfL) per 1-unit ln(MeHg) (95% CI)",
                     headers = c("beta (95% CI)", "p value", "p-int"),
                     left_header = "Model / vitamin K stratum", 
                     col_pos = c(0.02, 0.42, 0.72),
                     left_frac = 0.50,
                     lab_frac = 0.46)+
  ggplot2::theme(
    axis.text.x = element_text(size = 10),
    axis.title.x = ggtext::element_markdown(size = 10)
  )
p_td

cuts_h <- c(median = stats::median(d$Mercury_methyl, na.rm = TRUE),
            P75 = as.numeric(stats::quantile(d$Mercury_methyl, .75, na.rm = TRUE)))
h_rows <- list()
for (k in names(cuts_h)) for (side in c("lower", "higher")) {
  s <- d[if (side == "lower") d$Mercury_methyl < cuts_h[k]
         else d$Mercury_methyl >= cuts_h[k], ]
  f_h <- stats::as.formula(paste(
    "logSSSNFL ~ logMeHg + Vitamin_K_group +", paste(COV_FULL, collapse = " + ")))
  mm_h <- stats::glm(f_h, data = s, family = gaussian())
  ct_h <- lmtest::coeftest(mm_h, vcov. = sandwich::vcovHC(mm_h, type = "HC3"))
  tt <- "Vitamin_K_group1"
  h_rows[[length(h_rows) + 1L]] <- data.frame(
    label_y = paste0(k, " | ", side, " MeHg"), n = nrow(s),
    beta = unname(ct_h[tt, 1]),
    lo = unname(ct_h[tt, 1] - 1.96 * ct_h[tt, 2]),
    hi = unname(ct_h[tt, 1] + 1.96 * ct_h[tt, 2]),
    p  = unname(ct_h[tt, 4]), stringsAsFactors = FALSE)
}
hdat <- dplyr::bind_rows(h_rows)
hdat$t1 <- fmt_b(hdat$beta, hdat$lo, hdat$hi)
hdat$t2 <- vapply(hdat$p, fmt_p, character(1))
# ============================================================
# [Table] VK effect in the high-MeHg stratum: T25_HighMeHg_Strata.csv
# ============================================================
save_t(hdat[, c("label_y", "n", "beta", "lo", "hi", "p")],
       "T25_HighMeHg_Strata.csv")

p_hm <- forest_panel(hdat,
                     "beta for adequate vs inadequate vitamin K (95% CI)",
                     headers = c("beta (95% CI)", "p value"),
                     left_header = "MeHg stratum", lab_frac = 0.44)+
  ggplot2::theme(
    axis.text.x = element_text(size = 10),
    axis.title.x = ggtext::element_markdown(size = 10)
  )
p_hm

pA_s2 <- p_td + ggplot2::labs(
  title = "A", subtitle = NULL)
pB_s2 <- p_hm + ggplot2::labs(
  title = "B", subtitle = NULL)
p_s2 <- (pA_s2 | pB_s2) + patchwork::plot_layout(widths = c(1.3, 1)) +
  patchwork::plot_annotation(
    theme = ggplot2::theme(plot.title = ggplot2::element_text(
      size = 16, face = "bold", colour = "black", family = FONT)))
p_s2

p_s2 <- (pA_s2 / pB_s2) + patchwork::plot_layout(heights = c(1.3, 1)) +
  patchwork::plot_annotation(
    theme = ggplot2::theme(plot.title = ggplot2::element_text(
      size = 16, face = "bold", colour = "black", family = FONT)))
p_s2#780*560

save_f(p_s2, "FigureS2", 17, 6.5)

save_png(p_td, "FigureS2A_TwoDayRecall", 9.0, 5.4)
save_png(p_hm, "FigureS2B_HighMeHg",     9.0, 5.0)


# =============================================================================
# [Supplementary Figure S3] Spearman correlation heat map of core variables
# =============================================================================

cv <- c("logMeHg", "logSSSNFL", "Vitamin_K", "fish", "DR1TKCAL", "Age", "BMI",
        "logTHG", "logIHG")
cm <- stats::cor(d[, cv], use = "pairwise.complete.obs", method = "spearman")
cm_df <- reshape2::melt(cm); names(cm_df) <- c("Var1", "Var2", "rho")
LN_LAB <- c(logMeHg = "ln(MeHg)", logSSSNFL = "ln(sNfL)",
            Vitamin_K = "Vitamin K", fish = "Fish intake",
            DR1TKCAL = "Energy intake", Age = "Age", BMI = "BMI",
            logTHG = "ln(total Hg)", logIHG = "ln(inorganic Hg)")
cm_df$Var1 <- factor(unname(LN_LAB[as.character(cm_df$Var1)]),
                     levels = unname(LN_LAB[cv]))
cm_df$Var2 <- factor(unname(LN_LAB[as.character(cm_df$Var2)]),
                     levels = rev(unname(LN_LAB[cv])))
p_cor <- ggplot2::ggplot(cm_df, ggplot2::aes(Var1, Var2, fill = rho)) +
  ggplot2::geom_tile(colour = NA) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", rho)), size = 4.2,
                     family = FONT, colour = "black") +
  ggplot2::scale_fill_gradient2(low = "black", mid = "white", high = "grey45",
                                limits = c(-1, 1), name = "Spearman rho") +
  ggplot2::labs(x = NULL, y = NULL,
                title = "Spearman correlations among core variables") +
  ggplot2::theme_classic(base_size = BASE, base_family = FONT) +
  ggplot2::theme(text = ggplot2::element_text(colour = "black", family = FONT, size = BASE),
                 axis.text = ggplot2::element_text(colour = "black", family = FONT, size = BASE - 1),
                 axis.text.x = ggplot2::element_text(angle = 35, hjust = 1, colour = "black"),
                 legend.text = ggplot2::element_text(colour = "black", size = BASE - 1),
                 legend.title = ggplot2::element_text(colour = "black", size = BASE - 1),
                 axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
# [Table] Correlation matrix values: T01b_Correlation_Matrix.csv
save_t(data.frame(Var1 = as.character(cm_df$Var1), Var2 = as.character(cm_df$Var2),
                  rho = round(cm_df$rho, 4)), "T01b_Correlation_Matrix.csv")

save_f(p_cor, "FigureS3_CorrelationHeatmap", 9.5, 8)


# =============================================================================
# [Supplementary Figure S4] A: modifier screen; B: within-subgroup slope differences
# Panel A shares the same candidate modifiers, p-int and BH q with Table S2
# =============================================================================

ps <- data.frame(
  Modifier = mods,
  p_interaction = vapply(mods, function(v)
    tryCatch(inter_lrt(d, M2, v), error = function(z) NA_real_), numeric(1)),
  stringsAsFactors = FALSE)
ps$q_BH <- stats::p.adjust(ps$p_interaction, method = "BH")
pd <- ps[order(ps$p_interaction), ]
pd$name <- unname(MODNAME[pd$Modifier]); nR <- nrow(pd)
pd$y <- nR - seq_len(nR) + 1
xlR <- -0.62; xrR <- 1.55

pR1 <- ggplot2::ggplot(pd, ggplot2::aes(x = p_interaction, y = y)) +
  ggplot2::annotate("segment", x = 0.05, xend = 0.05, y = 0.35, yend = nR + 0.5,
                    linetype = 2, colour = "black", linewidth = .5) +
  ggplot2::geom_point(shape = 15, size = 3.2, colour = NAVY) +
  ggplot2::annotate("text", x = xlR + 0.02, y = pd$y, label = pd$name,
                    hjust = 0, size = FS + .25, family = FONT, colour = "black") +
  ggplot2::annotate("text", x = xlR + 0.02, y = nR + 0.85, label = "Modifier",
                    hjust = 0, size = FS + .25, family = FONT,
                    colour = "black", fontface = "bold") +
  ggplot2::geom_text(ggplot2::aes(x = 1.08, label = sprintf("%.3f", p_interaction)),
                     hjust = 0, size = FS, family = FONT, colour = "black") +
  ggplot2::geom_text(ggplot2::aes(x = 1.31, label = sprintf("%.3f", q_BH)),
                     hjust = 0, size = FS, family = FONT, colour = "black") +
  ggplot2::annotate("richtext", x = 1.08, y = nR + 0.85, label = HDR("p-int"),
                    hjust = 0, size = FS, family = FONT, fill = NA, label.colour = NA,
                    label.padding = ggplot2::unit(0, "lines"),
                    label.r = ggplot2::unit(0, "lines"), colour = "black") +
  ggplot2::annotate("richtext", x = 1.31, y = nR + 0.85, label = HDR("BH q"),
                    hjust = 0, size = FS, family = FONT, fill = NA, label.colour = NA,
                    label.padding = ggplot2::unit(0, "lines"),
                    label.r = ggplot2::unit(0, "lines"), colour = "black") +
  ggplot2::annotate("segment", x = xlR, xend = xrR, y = nR + 0.5, yend = nR + 0.5,
                    colour = "black", linewidth = .55) +
  ggplot2::annotate("segment", x = xlR, xend = xrR, y = nR + 1.18, yend = nR + 1.18,
                    colour = "black", linewidth = .55) +
  ggplot2::annotate("segment", x = xlR, xend = xrR, y = 0.35, yend = 0.35,
                    colour = "black", linewidth = .55) +
  ggplot2::scale_y_continuous(breaks = seq_len(nR), labels = rep("", nR),
                              limits = c(0.35, nR + 1.35), expand = c(0, 0)) +
  ggplot2::scale_x_continuous(limits = c(xlR, xrR), breaks = c(0, .25, .5, .75, 1),
                              expand = c(0, 0)) +
  ggplot2::labs(x = STX("p-interaction (dashed = 0.05)"), y = NULL) + TH +
  ggplot2::theme(panel.border = ggplot2::element_blank(),
                 axis.line = ggplot2::element_blank(),
                 axis.ticks.y = ggplot2::element_blank(),
                 axis.text.y = ggplot2::element_blank(),
                 axis.title.x = ggtext::element_markdown(
                   hjust = (0.5 - xlR) / (xrR - xlR),
                   family = FONT, size = BASE, colour = "black"))+ggplot2::theme(
                     axis.text.x = element_text(size = 10),
                     axis.title.x = ggtext::element_markdown(size = 10)
                   )
pR1

# --- Figure S4B: inadequate - adequate slope difference within subgroups ---

three_mods <- c("Age_group", "Gender", "BMI_group", "fish_any", "energy_hi",
                "Hypertension", "Diabetes_cat")
tw <- list()
for (v in three_mods) {
  for (L in sort(unique(as.character(d[[v]])))) {
    sub <- d[as.character(d[[v]]) == L, ]
    if (nrow(sub) < 60) next
    cov_use <- keep_cov(sub, setdiff(M2, v))
    e0 <- tryCatch(slope(sub[as.character(sub$Vitamin_K_group) == "0", ], cov_use, se = "OLS"),
                   error = function(z) NULL)
    e1 <- tryCatch(slope(sub[as.character(sub$Vitamin_K_group) == "1", ], cov_use, se = "OLS"),
                   error = function(z) NULL)
    if (is.null(e0) || is.null(e1)) next
    dif <- e0$beta - e1$beta; sed <- sqrt(e0$se^2 + e1$se^2)
    tw[[length(tw) + 1L]] <- data.frame(
      Modifier = v, label_y = lab(v, L), n0 = e0$n, n1 = e1$n,
      beta_inadequate = e0$beta, beta_adequate = e1$beta,
      beta = dif, lo = dif - 1.96 * sed, hi = dif + 1.96 * sed,
      p = 2 * stats::pnorm(-abs(dif / sed)))
  }
}
tw_tab <- dplyr::bind_rows(tw)
tw_tab$t1 <- fmt_b(tw_tab$beta, tw_tab$lo, tw_tab$hi)
tw_tab$t2 <- vapply(tw_tab$p, fmt_p, character(1))
tw_tab$t3 <- ifelse(tw_tab$p < 0.05, "significant", "not significant")
tw_tab$t4 <- sprintf("%d / %d", tw_tab$n0, tw_tab$n1)
# ============================================================
# [Table] Subgroup slope differences: T07_ThreeWay_Subgroup.csv
# ============================================================
save_t(tw_tab[, c("label_y", "n0", "n1", "beta_inadequate", "beta_adequate",
                  "beta", "lo", "hi", "p")], "T07_ThreeWay_Subgroup.csv")

p_tw <- forest_panel(tw_tab, "difference in MeHg slope (inadequate - adequate VK) (95% CI)",
                     headers = c("difference (95% CI)", "p value"),
                     left_header = "Subgroup", lab_frac = 0.46,
                     left_frac = 0.46) + ggplot2::theme(
                       axis.text.x = element_text(size = 10),
                       axis.title.x = ggtext::element_markdown(size = 10)
                     )
p_tw

pA_s4 <- pR1 + ggplot2::labs(
  title = "A", subtitle = NULL)
pB_s4 <- p_tw + ggplot2::labs(
  title = "B", subtitle = NULL)
p_s4 <- (pA_s4 | pB_s4) + patchwork::plot_layout(widths = c(1, 1.2)) +
  patchwork::plot_annotation(
    theme = ggplot2::theme(plot.title = ggplot2::element_text(
      size = 16, face = "bold", colour = "black", family = FONT)))
p_s4#Width: 1266  Height:491

save_f(p_s4, "FigureS4", 13.18, 5.11)
save_png(pR1,  "FigureS4A_ModifierScreen", 8.0, 8.0)
save_png(p_tw, "FigureS4B_Subgroup",        9.0, 8.0)


# =============================================================================
# [Supplementary Figure S5] Quantile regression of ln(sNfL)
# =============================================================================

taus <- seq(.1, .9, by = .1)
qr_rows <- list()
for (g in c("0", "1")) {
  sub <- d[as.character(d$Vitamin_K_group) == g, ]
  fq <- stats::as.formula(paste("logSSSNFL ~ logMeHg +",
                                paste(keep_cov(sub, M2), collapse = " + ")))
  for (tau in taus) {
    e <- tryCatch({
      q <- quantreg::rq(fq, tau = tau, data = sub)
      s <- summary(q, se = "ker")$coefficients
      b <- unname(s["logMeHg", 1]); se <- unname(s["logMeHg", 2])
      data.frame(Group = ifelse(g == "0", "Inadequate VK", "Adequate VK"),
                 tau = tau, beta = b, lo = b - 1.96 * se, hi = b + 1.96 * se)
    }, error = function(z) data.frame(
      Group = ifelse(g == "0", "Inadequate VK", "Adequate VK"),
      tau = tau, beta = NA_real_, lo = NA_real_, hi = NA_real_))
    qr_rows[[length(qr_rows) + 1L]] <- e
  }
}
qr_tab <- dplyr::bind_rows(qr_rows)
# ============================================================
# [Table] Quantile regression results: T09_Quantile_Regression.csv
# ============================================================
save_t(qr_tab, "T09_Quantile_Regression.csv")

p_qr <- ggplot2::ggplot(qr_tab, ggplot2::aes(tau, beta,
                                             linetype = Group, fill = Group)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), alpha = .15, colour = NA) +
  ggplot2::geom_line(linewidth = 0.8, colour = "black") +
  ggplot2::geom_point(size = 2.8, colour = "black") +
  ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "black") +
  ggplot2::scale_linetype_manual(
    values = c("Inadequate VK" = "dashed", "Adequate VK" = "solid"),
    breaks = c("Inadequate VK", "Adequate VK"), name = NULL) +
  ggplot2::scale_fill_manual(
    values = c("Inadequate VK" = "grey65", "Adequate VK" = "grey45"),
    breaks = c("Inadequate VK", "Adequate VK")) +
  ggplot2::guides(fill = "none", shape = "none") +
  ggplot2::labs(x = "sNfL quantile", y = "MeHg slope on ln(sNfL) (95% CI)") + TH +
  ggplot2::theme(
    legend.position = c(0.03, 0.97),
    legend.justification = c(0, 1),
    legend.title = ggplot2::element_blank(),
    legend.key = ggplot2::element_blank(),
    legend.background = ggplot2::element_rect(fill = "white", colour = NA)
  )
p_qr

save_f(p_qr, "FigureS5", 7.79, 4.31)


# =============================================================================
# [Supplementary Figure S6] Interaction beta from comparable sensitivity models
# HC3 robust SE and survey design-based SE
# =============================================================================

sens <- list()
add_sens <- function(label, e, comparable = "Yes", note = "") {
  sens[[length(sens) + 1L]] <<- data.frame(
    label_y = label, beta = e$beta, lo = e$lo, hi = e$hi, p = e$p, n = e$n,
    Comparable = comparable, Note = note, stringsAsFactors = FALSE)
}
ref <- inter_bin(d); add_sens("Main model (ln(MeHg) x AI-defined VK, M2)", ref, note = "HC3 robust SE")
add_sens("Crude (no covariates)", inter_bin(d, character()))
add_sens("Model 1 covariates (M1)", inter_bin(d, M1))
add_sens("Continuous covariates (COV_FULL)", inter_bin(d, COV_FULL))
add_sens("M2 + fish + energy (DR1TKCAL)", inter_bin(d, M2_FISH))
d_llod <- d; d_llod$logMeHg <- d_llod$logMeHg_LLOD
add_sens("MeHg < LLOD replaced by LLOD/sqrt(2)", inter_bin(d_llod), "No", "exposure re-defined")
d_wins <- d; d_wins$logMeHg <- d_wins$logMeHg_wins
add_sens("MeHg winsorised at P1/P99", inter_bin(d_wins), "No", "outlier-resistant")
d_both <- d[d$SSSNFL >= lloq, ]; d_both$logMeHg <- d_both$logMeHg_wins
add_sens("Winsorise + exclude sNfL < LLOQ", inter_bin(d_both), "No", "both censoring mechanisms")
add_sens("Total blood Hg instead of methylmercury", inter_bin(d, x = "logTHG"), "No", "species check")
add_sens("Inorganic Hg instead of methylmercury", inter_bin(d, x = "logIHG"), "No", "negative control")
add_sens("Exclude sNfL < LLOQ", inter_bin(d[d$SSSNFL >= lloq, ]))
add_sens("Two-day recall subgroup (n = 779)", inter_bin(d[d$recall2, ]))
add_sens("Exclude sNfL above P99", inter_bin(d[d$SSSNFL < quantile(d$SSSNFL, .99), ]))
add_sens("Exclude |Pearson residual| > 3", {
  m_lin <- stats::glm(stats::as.formula(paste(
    "logSSSNFL ~ logMeHg * Vitamin_K_group +", paste(M2, collapse = " + "))),
    data = d, family = gaussian())
  pr <- stats::residuals(m_lin, type = "pearson")
  inter_bin(d[if (length(pr) == nrow(d)) abs(pr) <= 3 else rep(TRUE, nrow(d)), ])
})
for (m in c("VK_med", "VK_q4", "VK_day1b", "VK_2dayb"))
  add_sens(paste("VK definition:", m), inter_bin(d, mod = m), "No", "alternative VK parameterisation")
add_sens("Continuous VK (per 50 \u03bcg/day)", inter_cont(d), "No", "continuous interaction")
for (w in c("WTMEC2YR", "WTDR2D", "WTSSNH2Y")) {
  e <- tryCatch({
    des <- survey::svydesign(ids = ~SDMVPSU, strata = ~SDMVSTRA,
                             weights = stats::as.formula(paste0("~", w)),
                             nest = TRUE, data = d[!is.na(d[[w]]), ])
    sm <- survey::svyglm(stats::as.formula(paste(
      "logSSSNFL ~ logMeHg * Vitamin_K_group +", paste(M2, collapse = " + "))),
      design = des)
    cc <- coef(summary(sm)); it <- "logMeHg:Vitamin_K_group1"
    b <- unname(cc[it, 1]); s <- unname(cc[it, 2])
    data.frame(beta = b, lo = b - 1.96 * s, hi = b + 1.96 * s,
               p = 2 * stats::pnorm(-abs(b / s)), n = nrow(des$variables))
  }, error = function(z) data.frame(beta = NA, lo = NA, hi = NA, p = NA, n = NA))
  add_sens(paste("Survey-weighted:", w), e, "Yes", "normal approximation (negative df.residual)")
}
# Collect all sensitivity models
sens_tab <- dplyr::bind_rows(sens)
# The forest plot includes only comparable sensitivity models
drop5 <- c("Main model (ln(MeHg) x AI-defined VK, M2)",
           "Crude (no covariates)",
           "Model 1 covariates (M1)",
           "Continuous covariates (COV_FULL)",
           "M2 + fish + energy (DR1TKCAL)")

# sens_core <- sens_tab[sens_tab$Comparable == "Yes" & !is.na(sens_tab$beta) &
#                         !(sens_tab$label_y %in% drop5), ]
sens_core <- sens_tab[sens_tab$Comparable == "Yes" & !is.na(sens_tab$beta) &
                        !(sens_tab$label_y %in% drop5) &
                        (sens_tab$label_y != "Two-day recall subgroup (n = 779)"), ]

sens_core$q_BH <- stats::p.adjust(sens_core$p, method = "BH")
# ============================================================
# [Table] All sensitivity analyses: T12_Sensitivity_Analyses.csv
# ============================================================
save_t(sens_tab, "T12_Sensitivity_Analyses.csv")
# ============================================================
# [Table] BH correction for comparable models: T12b_Sensitivity_FDR.csv
# ============================================================
save_t(sens_core[, c("label_y", "p", "q_BH")], "T12b_Sensitivity_FDR.csv")
sens_plot <- sens_core
sens_plot$t1 <- fmt_b(sens_plot$beta, sens_plot$lo, sens_plot$hi)
sens_plot$t2 <- vapply(sens_plot$p, fmt_p, character(1))
sens_plot$t3 <- vapply(sens_plot$q_BH, fmt_p, character(1))
sens_plot$t4 <- sprintf("%d", sens_plot$n)

p_sens <- forest_panel(sens_plot, "interaction beta (95% CI)",
                       headers = c("beta (95% CI)", "p value", "BH q", "n"),
                       left_header = "Adjusted models", lab_frac = 0.46,
                       left_frac = 0.44) +
  ggplot2::theme(
    axis.text.x = element_text(size = 10),
    axis.title.x = ggtext::element_markdown(size = 10))
p_sens

save_f(p_sens, "FigureS6", 8.99, 4.55)#863*437


# =============================================================================
# [Supplementary Figure S7] Adjusted RR for four-category joint exposure (sNfL > P75)
# =============================================================================

d$A <- as.integer(as.character(d$Vitamin_K_group) == "0")
d$B <- as.integer(d$logMeHg > stats::median(d$logMeHg, na.rm = TRUE))
reri_from <- function(dat) {
  mp <- stats::glm(stats::as.formula(paste("high_sNfL ~ A * B +",
                                           paste(M2, collapse = " + "))),
                   data = dat, family = stats::poisson())
  V <- sandwich::vcovHC(mp, type = "HC3"); b <- stats::coef(mp)
  k <- c("A", "B", "A:B")
  rr <- function(v) exp(sum(b[k] * v))
  rA <- rr(c(1, 0, 0)); rB <- rr(c(0, 1, 0)); rAB <- rr(c(1, 1, 1))
  c(RR_A = rA, RR_B = rB, RR_AB = rAB, RERI = rAB - rA - rB + 1,
    AP = (rAB - rA - rB + 1) / rAB, S = (rAB - 1) / ((rA - 1) + (rB - 1)))
}
point <- reri_from(d)

save_t(data.frame(
  Group = c("Adequate VK + low MeHg (reference)", "Inadequate VK + low MeHg",
            "Adequate VK + high MeHg", "Inadequate VK + high MeHg"),
  RR = round(c(1.00, as.numeric(point["RR_A"]), as.numeric(point["RR_B"]),
               as.numeric(point["RR_AB"])), 3)),
  "T10_Joint_VK_MeHg_RR.csv")
four <- data.frame(
  Group = c("Adequate VK + low MeHg", "Inadequate VK + low MeHg",
            "Adequate VK + high MeHg", "Inadequate VK + high MeHg"),
  RR = c(1.00, as.numeric(point["RR_A"]), as.numeric(point["RR_B"]),
         as.numeric(point["RR_AB"])))
four$label <- c("1.00 (Reference)", sprintf("%.2f", four$RR[2]),
                sprintf("%.2f", four$RR[3]), sprintf("%.2f", four$RR[4]))
four$Group <- factor(four$Group, levels = four$Group)

p_reri <- ggplot2::ggplot(four, ggplot2::aes(Group, RR)) +
  ggplot2::geom_col(width = .62,
                    fill = c("white", "grey78", "grey45", "black"),
                    colour = "black", linewidth = .6) +
  ggplot2::geom_hline(yintercept = 1, linetype = 2, colour = "black") +
  ggplot2::geom_text(ggplot2::aes(label = label), hjust = -0.12, size = 4.6,
                     family = FONT, colour = "black") +
  ggplot2::geom_text(ggplot2::aes(y = 0.06, label = ifelse(Group ==
                                                             "Adequate VK + low MeHg", "Reference", "")),
                     hjust = 0, size = 4.2, family = FONT, colour = "black", fontface = "bold") +
  ggplot2::coord_flip() +
  ggplot2::scale_y_continuous(limits = c(0, max(four$RR) * 1.35)) +
  ggplot2::labs(x = NULL, y = "Adjusted risk ratio for elevated sNfL (>P75)",
                ) + TH
p_reri

save_f(p_reri, "FigureS7", 7.76, 3.64)


# =============================================================================
# [Supplementary Table S1] Sequentially adjusted models (HC3 robust SE)
# ln(MeHg) main term in the interaction model = inadequate VK slope
# Interaction coefficient = adequate - inadequate slope difference
# =============================================================================

seq_spec <- list(
  "Model 1  Crude" = list(cov = character(),
    added = "None",
    full = "None"),
  "Model 2  Demographics" = list(cov = DEMO,
    added = "Age (20-44 / 45-75 y), Sex, Race, Education, Marital status, Annual household income",
    full = "Age (20-44 / 45-75 y), Sex, Race, Education, Marital status, Annual household income"),
  "Model 3  + Lifestyle / anthropometry" = list(cov = M1,
    added = "Smoking status, Alcohol consumption, Physical activity (Low / Moderate / Vigorous), BMI (<25 / 25-29.9 / \u226530 kg/m2)",
    full = "Age, Sex, Race, Education, Marital status, Annual household income, Smoking status, Alcohol consumption, Physical activity, BMI"),
  "Model 4  + Comorbidity (main model)" = list(cov = M2,
    added = "Hypertension (Yes / No), Diabetes (Yes / No)",
    full = "Age, Sex, Race, Education, Marital status, Annual household income, Smoking status, Alcohol consumption, Physical activity, BMI, Hypertension, Diabetes"),
  "Model 5  + Fish / energy" = list(cov = M2_FISH,
    added = "Fish / shellfish intake (24-h recall), Energy intake DR1TKCAL (kcal/day), both continuous",
    full = "Model 4 covariates + Fish / shellfish intake + Energy intake (DR1TKCAL)"),
  "Model 6  Continuous covariates" = list(cov = COV_FULL,
    added = "Age (continuous, years), BMI (continuous, kg/m2), DMDMARTL (6 original categories), Diabetes (3 original categories); all other covariates as in Model 4",
    full = "Age (continuous), Sex, Race, Education, DMDMARTL (6 levels), Annual household income, Smoking status, Alcohol consumption, BMI (continuous), Physical activity, Hypertension, Diabetes (3 levels)"))
seq_rows <- list()
for (nm in names(seq_spec)) {
  m <- model_frame(seq_spec[[nm]]$cov)
  seq_rows[[nm]] <- data.frame(
    Model = nm,
    Role_of_vitamin_K = "Effect modifier (ln(MeHg) x VK interaction term)",
    Covariates_added_at_this_step = seq_spec[[nm]]$added,
    Full_covariate_set = seq_spec[[nm]]$full,
    beta_MeHg_inadequate = fmt_b(m$beta_inad, m$lo_inad, m$hi_inad),
    p_MeHg = signif(m$p_inad, 3),
    beta_interaction = fmt_b(m$beta_int, m$lo_int, m$hi_int),
    p_interaction = signif(m$p_int, 3),
    AIC = round(m$AIC, 1), n = m$n,
    beta = m$beta_int, lo = m$lo_int, hi = m$hi_int,
    label_y = nm, stringsAsFactors = FALSE)
}
seq_tab <- dplyr::bind_rows(seq_rows)
# ============================================================
# [Table] Beta, p values and AIC of sequential models: T03_Sequential_Models.csv
# ============================================================
save_t(seq_tab[, 1:11], "T03_Sequential_Models.csv")


# =============================================================================
# [Supplementary Table S2] Beta and BH q across candidate-modifier subgroups
# =============================================================================

scr <- list()
for (v in mods) {
  lev <- sort(unique(as.character(d[[v]])))
  cov_use <- keep_cov(d, setdiff(M2, v))
  pi <- tryCatch(inter_lrt(d, M2, v), error = function(z) NA_real_)
  for (L in lev) {
    sub <- d[as.character(d[[v]]) == L, ]
    if (nrow(sub) < 40) next
    e <- tryCatch(slope(sub, cov_use, se = "OLS"), error = function(z) NULL)
    if (is.null(e)) next
    scr[[length(scr) + 1L]] <- data.frame(
      Modifier = v, Level = L, label_y = lab(v, L), n = e$n,
      beta = e$beta, lo = e$lo, hi = e$hi, p = e$p,
      p_interaction = pi)
  }
}
scr_tab <- dplyr::bind_rows(scr)
scr_tab <- dplyr::left_join(scr_tab, ps[, c("Modifier", "q_BH")], by = "Modifier")
# one p-interaction / BH q per modifier, printed on that modifier's first row
scr_tab <- scr_tab %>% dplyr::group_by(Modifier) %>% dplyr::mutate(
  first = dplyr::row_number() == 1) %>% dplyr::ungroup()
scr_tab$t1 <- fmt_b(scr_tab$beta, scr_tab$lo, scr_tab$hi)
scr_tab$t2 <- vapply(scr_tab$p, fmt_p, character(1))
scr_tab$t3 <- ifelse(scr_tab$first, vapply(scr_tab$p_interaction, fmt_p, character(1)), "")
scr_tab$t4 <- ifelse(scr_tab$first, vapply(scr_tab$q_BH, fmt_p, character(1)), "")
scr_tab$star <- ifelse(scr_tab$first & scr_tab$p_interaction < 0.05, " *", "")
scr_tab$t3 <- paste0(scr_tab$t3, scr_tab$star)
# ============================================================
# [Table] Modifier screen results: T06_Screen_For_Figure.csv
# ============================================================
save_t(scr_tab[, c("Modifier", "label_y", "n", "beta", "lo", "hi", "p",
                    "p_interaction", "q_BH")], "T06_Screen_For_Figure.csv")
