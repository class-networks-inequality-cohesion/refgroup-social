# =============================================================================
# Study 2 with the Oesch mobility trajectories
# -----------------------------------------------------------------------------
# Same sample, outcome, network diversity measure, controls and model as the
# paper's Study 2 (00-main_analysis.Rmd, chunks prep-analysis-data and
# table0001-0002): market justice preferences (standardized), network diversity
# (PCA of entropy, network size and cross-class ties) decomposed within (WE)
# and between (BE), weighted multilevel model with a random intercept.
# The ISCO-based mobility profile is replaced by the Oesch trajectory built in
# prod_prep-oesch.R with 3 Oesch classes (Oesch 2006, Table 3, collapsed):
# working class < lower-middle class (semi-professionals, associate managers,
# small business owners) < upper-middle class (Oesch-5 class 1). Waves out of
# paid work are split into retired / unemployed / other; entries into and exits
# from paid work are not upward or downward mobility.
#
# Models: M1 mobility; M2 network diversity; M3 both; M4 diversity (WE) x mobility.
# Output: output/tables/table_study2_oesch_class3.html
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, lme4, texreg)

# ---- Study 2 sample (as in 00-main_analysis.Rmd) -----------------------------
load(here::here("input/data/proc/analytic_panel_listwise.RData")); paneldata137 <- paneldata
militares <- paneldata137 %>% filter(isco08_1lvl == "0000")
paneldata137 <- paneldata137 %>%
  filter(!id %in% militares$id) %>%
  select(id, time,
         market, just_educ, just_salud, just_pension,
         n_total, isei_avg, entropy_contacts, know_total, crossclass, strong_tie,
         sex, age, parenteducw1, migrationw1, isco_father, partner,
         isei_c, isco03_neet,
         mobility_cat_adj_isco3, mobility_cat_unadj, mobility_cat_adj_isco3b, mobility_cat_adj_isco3c,
         mobility_cat_adj_isco3d, mobility_cat_adj_egp3, moves,
         ponderador02, weights1, atricion) %>%
  na.omit()
pca_fit_v10 <- psych::pca(r = as.data.frame(paneldata137) %>% select("entropy_contacts", "know_total", "crossclass"),
                          nfactors = 1, rotate = "oblimin", scores = TRUE, missing = TRUE,
                          cor = "cor", weight = paneldata137$ponderador02)
paneldata137$diversityclass <- as.numeric(pca_fit_v10$scores)
paneldata137$parenteducw1 <- factor(paneldata137$parenteducw1, ordered = FALSE)
paneldata137$migrationw1  <- factor(paneldata137$migrationw1, ordered = FALSE)
paneldata137$time <- car::recode(paneldata137$time, recodes = "3=2;7=3")
paneldata137$market1 <- as.numeric(scale(paneldata137$market))
paneldata137$diversityclass_gm <- ave(paneldata137$diversityclass, paneldata137$id, FUN = mean)
paneldata137$diversityclass_gc <- paneldata137$diversityclass - paneldata137$diversityclass_gm
paneldata137$partner_gm <- ave(paneldata137$partner, paneldata137$id, FUN = mean)
paneldata137$time <- factor(paneldata137$time)
paneldata137 <- as.data.frame(paneldata137)
cat("Study 2 sample:", nrow(paneldata137), "observations,", n_distinct(paneldata137$id), "respondents\n")

# ---- Oesch trajectories --------------------------------------------------------
if (!file.exists(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))) source(here::here("other analysis/processing/prod_prep-oesch.R"))
load(here::here("other analysis/input/data/proc/elsoc_oesch.RData"))   # oesch_traj
d2 <- paneldata137 %>% mutate(id_chr = as.character(id)) %>%      # id is a factor in the Study 2 panel
  left_join(oesch_traj %>% transmute(id_chr = as.character(id), prof_c3), by = "id_chr")
cat("Respondents without an Oesch trajectory (fewer than 2 observed positions):",
    n_distinct(d2$id[is.na(d2$prof_c3)]), "\n")

# Respondents with a single observed position have no trajectory. They are kept in a
# category of their own ("Single observation") so that the sample is the paper's
# Study 2 sample. They contribute no within variation in network diversity.
add_single <- function(v) {
  lv <- levels(v); v <- as.character(v)
  factor(ifelse(is.na(v), "Single observation", v), levels = c(lv, "Single observation"))
}
d2$prof_c3 <- add_single(d2$prof_c3)

ctrl <- "sex + age + parenteducw1 + migrationw1 + partner + partner_gm + time"
fit <- function(rhs, data) lme4::lmer(as.formula(paste("market1 ~", rhs, "+", ctrl, "+ (1 | id)")),
                                      data = data, weights = weights1)

run_version <- function(traj_var, ref, lab, file, caption_traj) {
  x <- d2 %>% filter(!is.na(.data[[traj_var]]))
  x$traj <- relevel(droplevels(x[[traj_var]]), ref = ref)
  cat("\n", caption_traj, ": ", nrow(x), " observations, ", n_distinct(x$id), " respondents\n", sep = "")
  print(table(x$traj[!duplicated(x$id)]))
  m <- list(
    `M1 Mobility`    = fit("traj", x),
    `M2 Diversity`   = fit("diversityclass_gc + diversityclass_gm", x),
    `M3 Both`        = fit("traj + diversityclass_gc + diversityclass_gm", x),
    `M4 Interaction` = fit("traj * diversityclass_gc + diversityclass_gm", x))
  print(sapply(m, function(z) c(singular = isSingular(z), warnings = length(z@optinfo$conv$lme4$messages))))
  # joint test of the interaction (ML refit)
  a <- suppressMessages(anova(m[[3]], m[[4]], refit = TRUE))
  lr <- sprintf("%.1f (df = %d, p = %.3f)", a$Chisq[2], a$Df[2], a$`Pr(>Chisq)`[2])

  map <- c(setNames(as.list(lab), paste0("traj", names(lab))),
           list(diversityclass_gc = "Network diversity (WE)", diversityclass_gm = "Network diversity (BE)"),
           setNames(as.list(paste0(lab, " × diversity (WE)")), paste0("traj", names(lab), ":diversityclass_gc")),
           list(partner = "Partner (WE)", partner_gm = "Partner (BE)", age = "Age", sex = "Female",
                time2 = "2018", time3 = "2023", "(Intercept)" = "Constant"))
  # rows actually present (single-observation respondents have no within variation, so their
  # interaction term is not estimable and is dropped)
  n_traj <- sum(paste0("traj", names(lab)) %in% names(fixef(m[[1]])))
  n_int  <- sum(paste0("traj", names(lab), ":diversityclass_gc") %in% names(fixef(m[[4]])))
  args <- list(unname(m), digits = 3, stars = c(0.001, 0.01, 0.05, 0.1), symbol = "+",
               custom.model.names = names(m), custom.coef.map = map,
               groups = setNames(list(1:n_traj, (n_traj + 1):(n_traj + 2), (n_traj + 3):(n_traj + 2 + n_int)),
                                 c(paste0("Mobility trajectory (ref. ", tolower(ref), ")"), "Network diversity",
                                   "Diversity (WE) × mobility")),
               custom.gof.rows = list("Parental education, migration" = rep("Yes", 4),
                                      "LR test interaction" = c("", "", "", lr)),
               include.aic = FALSE, include.loglik = FALSE)
  print(do.call(screenreg, args))
  do.call(htmlreg, c(args, list(
    file = here::here(file), caption.above = TRUE,
    caption = paste0("Market justice preferences, Oesch mobility trajectories (", caption_traj, ") and network diversity (Study 2 sample)"),
    custom.note = paste0("%stars. Weighted multilevel models (REML) with a random intercept by respondent. ",
                         "Dependent variable: market justice preferences (z-score), 2016, 2018 and 2023. ",
                         "Network diversity: PCA of entropy, network size and cross-class ties; WE = within, BE = between. ",
                         "Controls: sex, age, parental education, migration background, partner (WE, BE), wave. ",
                         "Entries into and exits from paid work are not counted as upward or downward mobility. ",
                         "Single observation: respondents with one observed position (no trajectory)."),
    css.td = "padding-left: 4px; padding-right: 4px;",
    css.th = "font-weight: bold; text-align: center; padding-left: 4px; padding-right: 4px;")))
  invisible(m)
}

lab_work <- c("Entry into paid work" = "Entry into work", "Exit from paid work" = "Exit from work",
              "Stable: retired" = "Stable retired", "Stable: unemployed" = "Stable unemployed",
              "Stable: out of work, other/mixed" = "Stable out of work, other",
              "Single observation" = "Single observation")
m_c3 <- run_version("prof_c3", "Stable: working class",
                    c("Stable: lower-middle class" = "Stable lower-middle", "Stable: upper-middle class" = "Stable upper-middle",
                      "Upward (to a higher class)" = "Upward", "Downward (to a lower class)" = "Downward", lab_work),
                    "other analysis/output/tables/table_study2_oesch_class3.html", "3 classes")

# =============================================================================
# Comparison: the paper's ISCO 3 tiers with NEET disaggregated
# -----------------------------------------------------------------------------
# Positions as in the paper (isco03_neet: 1 low, 2 middle, 3 high ISCO-08 skill
# tiers; 4 = out of paid work), waves 2016, 2018, 2021, 2023 (df1). Same rules
# as the Oesch trajectories: out of paid work split into retired / unemployed /
# other (m02); entries into and exits from paid work are not upward/downward;
# first vs last observed position with the 75% rule; at least 2 positions;
# missing occupation = missing (not NEET).
# =============================================================================
load(here::here("input/data/proc/analytic_panel_na.RData"))   # df1
modal75 <- function(v) { if (length(v) < 3) return(NA); tb <- table(v); if (max(tb) / length(v) >= 0.75) names(tb)[which.max(tb)] else NA }
oow_lv <- c("retired", "unemployed", "other")
stable_lab <- function(x) switch(x, retired = "Stable: retired", unemployed = "Stable: unemployed",
                                 other = "Stable: out of work, other/mixed", paste0("Stable: ", x, " tier"))
traj_isco <- function(p) {
  p <- p[!is.na(p)]; if (length(p) < 2) return(NA_character_)
  m <- modal75(p); if (!is.na(m)) return(stable_lab(m))
  f <- p[1]; l <- p[length(p)]
  if (f == l) return(stable_lab(f))
  if (f %in% oow_lv && l %in% oow_lv) return("Stable: out of work, other/mixed")
  if (f %in% oow_lv) return("Entry into paid work")
  if (l %in% oow_lv) return("Exit from paid work")
  if (match(l, c("low", "middle", "high")) > match(f, c("low", "middle", "high"))) "Upward (to a higher tier)" else "Downward (to a lower tier)"
}
lv_isco <- c("Stable: low tier", "Stable: middle tier", "Stable: high tier", "Upward (to a higher tier)", "Downward (to a lower tier)",
             "Entry into paid work", "Exit from paid work", "Stable: retired", "Stable: unemployed", "Stable: out of work, other/mixed")
traj_isco_df <- as.data.frame(df1) %>% arrange(id, ola) %>%
  mutate(pos = case_when(isco03_neet %in% 1:3 ~ c("low", "middle", "high")[isco03_neet],
                         isco03_neet == 4 & m02 == 5 ~ "retired",
                         isco03_neet == 4 & m02 == 6 ~ "unemployed",
                         isco03_neet == 4 ~ "other")) %>%
  group_by(id) %>% summarise(prof_isco = traj_isco(pos), .groups = "drop") %>%
  mutate(id_chr = as.character(id), prof_isco = factor(prof_isco, levels = lv_isco)) %>% select(id_chr, prof_isco)
d2 <- d2 %>% left_join(traj_isco_df, by = "id_chr")
d2$prof_isco <- add_single(d2$prof_isco)   # single observed position -> own category

m_isco <- run_version("prof_isco", "Stable: low tier",
                      c("Stable: middle tier" = "Stable middle tier", "Stable: high tier" = "Stable high tier",
                        "Upward (to a higher tier)" = "Upward", "Downward (to a lower tier)" = "Downward", lab_work),
                      "other analysis/output/tables/table_study2_isco3_neet.html", "ISCO 3 tiers, NEET disaggregated")

# ---- AME of network diversity (within) by trajectory, from the interaction model ----
ame_by_traj <- function(m, data_traj) {
  b <- fixef(m); V <- as.matrix(vcov(m))
  bind_rows(lapply(levels(data_traj), function(k) {
    L <- setNames(rep(0, length(b)), names(b)); L["diversityclass_gc"] <- 1
    ik <- paste0("traj", k, ":diversityclass_gc"); if (ik %in% names(b)) L[ik] <- 1
    data.frame(traj = k, ame = sum(L * b), se = sqrt(drop(t(L) %*% V %*% L)))
  })) %>% mutate(lo = ame - 1.96 * se, hi = ame + 1.96 * se, p = 2 * pnorm(-abs(ame / se)))
}
x_isco <- d2 %>% filter(!is.na(prof_isco)); x_isco$traj <- relevel(droplevels(x_isco$prof_isco), ref = "Stable: low tier")
ame_isco <- ame_by_traj(m_isco[["M4 Interaction"]], x_isco$traj) %>%
  left_join(x_isco %>% filter(!duplicated(id)) %>% count(traj = as.character(traj), name = "n"), by = "traj") %>%
  filter(traj != "Single observation")   # no within variation: the AME is not estimable for this group
cat("\nAME of network diversity (WE) by trajectory, ISCO 3 tiers with NEET disaggregated:\n")
print(ame_isco %>% mutate(across(c(ame, se, lo, hi), ~ round(.x, 3)), p = signif(p, 2)), row.names = FALSE)

# ---- reference: the paper's original mobility profile (NEET as the lowest rung) ----
d2$prof_paper <- relevel(factor(car::recode(as.character(d2$mobility_cat_adj_isco3),
  "c('Downward (Any to NEET)','Downward (H to L)','Downward (H to M)','Downward (M to L)')='Downward';
   c('Upward (L to H)','Upward (L to M)','Upward (M to H)','Upward (NEET to Any)')='Upward'")), ref = "Stable: low")
xp <- d2 %>% filter(!is.na(prof_isco)); xp$traj <- xp$prof_paper        # same respondents as the disaggregated version
mp3 <- fit("traj + diversityclass_gc + diversityclass_gm", xp); mp4 <- fit("traj * diversityclass_gc + diversityclass_gm", xp)
ap <- suppressMessages(anova(mp3, mp4, refit = TRUE))
cat("\nPaper's original profile, same respondents: LR test interaction chi2 =", round(ap$Chisq[2], 1), "df =", ap$Df[2],
    "p =", signif(ap$`Pr(>Chisq)`[2], 3), "\n")
print(ame_by_traj(mp4, xp$traj) %>% mutate(across(c(ame, se, lo, hi), ~ round(.x, 3)), p = signif(p, 2)), row.names = FALSE)

# =============================================================================
# Comparison: the paper's EGP 3 levels with NEET disaggregated
# -----------------------------------------------------------------------------
# Positions as in the paper (egp3: 1 low, 2 middle, 3 high; 99 = out of paid
# work), waves 2016, 2018, 2021, 2023 (df1). Same rules as above. Note: the
# paper recoded a missing EGP class as NEET (c(99,NA)=0), which affects 165
# person-waves of people in paid work without an EGP class; here they are missing.
# =============================================================================
traj_egp_df <- as.data.frame(df1) %>% arrange(id, ola) %>%
  mutate(e = as.character(egp3),
         pos = case_when(e %in% c("1", "2", "3") ~ c("low", "middle", "high")[as.numeric(e)],
                         e == "99" & m02 == 5 ~ "retired",
                         e == "99" & m02 == 6 ~ "unemployed",
                         e == "99" ~ "other")) %>%
  group_by(id) %>% summarise(prof_egp = traj_isco(pos), .groups = "drop") %>%
  mutate(id_chr = as.character(id), prof_egp = factor(prof_egp, levels = lv_isco)) %>% select(id_chr, prof_egp)
d2 <- d2 %>% left_join(traj_egp_df, by = "id_chr")
d2$prof_egp <- add_single(d2$prof_egp)   # single observed position -> own category

m_egp <- run_version("prof_egp", "Stable: low tier",
                     c("Stable: middle tier" = "Stable middle EGP", "Stable: high tier" = "Stable high EGP",
                       "Upward (to a higher tier)" = "Upward", "Downward (to a lower tier)" = "Downward", lab_work),
                     "other analysis/output/tables/table_study2_egp3_neet.html", "EGP 3 levels, NEET disaggregated")
x_egp <- d2; x_egp$traj <- relevel(droplevels(x_egp$prof_egp), ref = "Stable: low tier")
ame_egp <- ame_by_traj(m_egp[["M4 Interaction"]], x_egp$traj) %>%
  left_join(x_egp %>% filter(!duplicated(id)) %>% count(traj = as.character(traj), name = "n"), by = "traj") %>%
  filter(traj != "Single observation")
cat("\nAME of network diversity (WE) by trajectory, EGP 3 levels with NEET disaggregated:\n")
print(ame_egp %>% mutate(across(c(ame, se, lo, hi), ~ round(.x, 3)), p = signif(p, 2)), row.names = FALSE)

# ---- reference: the paper's original EGP profile, and its Upward/Downward split ----
d2$prof_paper_egp <- relevel(factor(car::recode(as.character(d2$mobility_cat_adj_egp3),
  "c('Downward (Any to NEET)','Downward (H to L)','Downward (H to M)','Downward (M to L)')='Downward';
   c('Upward (L to H)','Upward (L to M)','Upward (M to H)','Upward (NEET to Any)')='Upward'")), ref = "Stable: low")
xe <- d2; xe$traj <- xe$prof_paper_egp
ae <- suppressMessages(anova(fit("traj + diversityclass_gc + diversityclass_gm", xe), m_pe <- fit("traj * diversityclass_gc + diversityclass_gm", xe), refit = TRUE))
cat("\nPaper's original EGP profile: LR test interaction chi2 =", round(ae$Chisq[2], 1), "df =", ae$Df[2], "p =", signif(ae$`Pr(>Chisq)`[2], 3), "\n")
print(ame_by_traj(m_pe, xe$traj) %>% mutate(across(c(ame, se, lo, hi), ~ round(.x, 3)), p = signif(p, 2)), row.names = FALSE)
xe$traj <- relevel(factor(dplyr::case_when(
  xe$mobility_cat_adj_egp3 == "Upward (NEET to Any)" ~ "Upward: NEET to any (entry)",
  xe$prof_paper_egp == "Upward" ~ "Upward: between classes",
  xe$mobility_cat_adj_egp3 == "Downward (Any to NEET)" ~ "Downward: any to NEET (exit)",
  xe$prof_paper_egp == "Downward" ~ "Downward: between classes",
  TRUE ~ as.character(xe$prof_paper_egp))), ref = "Stable: low")
m_pe_split <- fit("traj * diversityclass_gc + diversityclass_gm", xe)
cat("\nPaper's EGP profile with Upward/Downward split:\n")
print(ame_by_traj(m_pe_split, xe$traj) %>% left_join(xe %>% filter(!duplicated(id)) %>% count(traj = as.character(traj), name = "n"), by = "traj") %>%
        mutate(across(c(ame, se, lo, hi), ~ round(.x, 3)), p = signif(p, 2)), row.names = FALSE)

# =============================================================================
# ISCO 3 tiers (NEET disaggregated): trajectory x diversity WE and BE together
# -----------------------------------------------------------------------------
# M4: trajectory x diversity (WE); M5: trajectory x diversity (WE) + trajectory x
# diversity (BE), so that the within interactions are net of trajectory-specific
# between slopes.
# =============================================================================
m4_i <- m_isco[["M4 Interaction"]]
m5_i <- fit("traj * diversityclass_gc + traj * diversityclass_gm", x_isco)
lr_be <- suppressMessages(anova(m4_i, m5_i, refit = TRUE))
m3_be <- fit("traj * diversityclass_gm + diversityclass_gc", x_isco)
lr_we <- suppressMessages(anova(m3_be, m5_i, refit = TRUE))
fmt_lr <- function(a) sprintf("%.1f (df = %d, p = %.3f)", a$Chisq[2], a$Df[2], a$`Pr(>Chisq)`[2])
cat("\nISCO: adding trajectory x diversity (BE) to M4:", fmt_lr(lr_be), "\n")
cat("ISCO: trajectory x diversity (WE), net of trajectory x diversity (BE):", fmt_lr(lr_we), "\n")

lab_i <- c("Stable: middle tier" = "Stable middle tier", "Stable: high tier" = "Stable high tier",
           "Upward (to a higher tier)" = "Upward", "Downward (to a lower tier)" = "Downward", lab_work)
map_i <- c(setNames(as.list(lab_i), paste0("traj", names(lab_i))),
           list(diversityclass_gc = "Network diversity (WE)", diversityclass_gm = "Network diversity (BE)"),
           setNames(as.list(paste0(lab_i, " × diversity (WE)")), paste0("traj", names(lab_i), ":diversityclass_gc")),
           setNames(as.list(paste0(lab_i, " × diversity (BE)")), paste0("traj", names(lab_i), ":diversityclass_gm")),
           list(partner = "Partner (WE)", partner_gm = "Partner (BE)", age = "Age", sex = "Female",
                time2 = "2018", time3 = "2023", "(Intercept)" = "Constant"))
n_main <- sum(paste0("traj", names(lab_i)) %in% names(fixef(m5_i)))
n_we   <- sum(paste0("traj", names(lab_i), ":diversityclass_gc") %in% names(fixef(m5_i)))
n_be   <- sum(paste0("traj", names(lab_i), ":diversityclass_gm") %in% names(fixef(m5_i)))
args_i <- list(list(m4_i, m5_i), digits = 3, stars = c(0.001, 0.01, 0.05, 0.1), symbol = "+",
               custom.model.names = c("M4 WE interaction", "M5 WE + BE interactions"), custom.coef.map = map_i,
               groups = setNames(list(1:n_main, (n_main + 1):(n_main + 2), (n_main + 3):(n_main + 2 + n_we),
                                      (n_main + 3 + n_we):(n_main + 2 + n_we + n_be)),
                                 c("Mobility trajectory (ref. stable low tier)", "Network diversity",
                                   "Diversity (WE) × mobility", "Diversity (BE) × mobility")),
               custom.gof.rows = list("LR test trajectory × diversity (BE)" = c("", fmt_lr(lr_be)),
                                      "LR test trajectory × diversity (WE), net of BE" = c("", fmt_lr(lr_we))),
               include.aic = FALSE, include.loglik = FALSE)
print(do.call(screenreg, args_i))
do.call(htmlreg, c(args_i, list(
  file = here::here("other analysis/output/tables/table_study2_isco3_neet_we_be.html"), caption.above = TRUE,
  caption = "Market justice preferences: ISCO 3-tier trajectories (NEET disaggregated) interacted with network diversity within and between (Study 2 sample)",
  custom.note = paste0("%stars. Weighted multilevel models (REML), random intercept by respondent. Dependent variable: market justice ",
                       "preferences (z-score). WE = within, BE = between. Controls: sex, age, parental education, migration background, ",
                       "partner (WE, BE), wave. Single observation: respondents with one observed position; no within variation."),
  css.td = "padding-left: 4px; padding-right: 4px;",
  css.th = "font-weight: bold; text-align: center; padding-left: 4px; padding-right: 4px;")))

ame_we_m5 <- ame_by_traj(m5_i, x_isco$traj) %>% filter(traj != "Single observation")
cat("\nAME of network diversity (WE) by trajectory: M4 vs M5\n")
print(ame_isco %>% select(traj, n, ame_M4 = ame, se_M4 = se) %>%
        left_join(ame_we_m5 %>% select(traj, ame_M5 = ame, se_M5 = se, p_M5 = p), by = "traj") %>%
        mutate(across(c(ame_M4, se_M4, ame_M5, se_M5), ~ round(.x, 3)), p_M5 = signif(p_M5, 2)), row.names = FALSE)

# =============================================================================
# Paper 2 original trajectory (ISCO 3 tiers, NEET collapsed): WE and BE interactions
# -----------------------------------------------------------------------------
# Same M4 / M5 comparison with the paper's mobility profile (Stable: low,
# middle, high, NEET; Upward and Downward include moves into and out of NEET).
# =============================================================================
xp2 <- d2; xp2$traj <- xp2$prof_paper
m4_p <- fit("traj * diversityclass_gc + diversityclass_gm", xp2)
m5_p <- fit("traj * diversityclass_gc + traj * diversityclass_gm", xp2)
lr_be_p <- suppressMessages(anova(m4_p, m5_p, refit = TRUE))
lr_we_p <- suppressMessages(anova(fit("traj * diversityclass_gm + diversityclass_gc", xp2), m5_p, refit = TRUE))
cat("\nPaper trajectory: adding trajectory x diversity (BE) to M4:", fmt_lr(lr_be_p), "\n")
cat("Paper trajectory: trajectory x diversity (WE), net of trajectory x diversity (BE):", fmt_lr(lr_we_p), "\n")
lab_p <- c("Stable: middle" = "Stable middle", "Stable: high" = "Stable high", "Stable: NEET" = "Stable NEET",
           "Upward" = "Upward", "Downward" = "Downward")
map_p <- c(setNames(as.list(lab_p), paste0("traj", names(lab_p))),
           list(diversityclass_gc = "Network diversity (WE)", diversityclass_gm = "Network diversity (BE)"),
           setNames(as.list(paste0(lab_p, " × diversity (WE)")), paste0("traj", names(lab_p), ":diversityclass_gc")),
           setNames(as.list(paste0(lab_p, " × diversity (BE)")), paste0("traj", names(lab_p), ":diversityclass_gm")),
           list(partner = "Partner (WE)", partner_gm = "Partner (BE)", age = "Age", sex = "Female",
                time2 = "2018", time3 = "2023", "(Intercept)" = "Constant"))
args_p <- list(list(m4_p, m5_p), digits = 3, stars = c(0.001, 0.01, 0.05, 0.1), symbol = "+",
               custom.model.names = c("M4 WE interaction", "M5 WE + BE interactions"), custom.coef.map = map_p,
               groups = list("Mobility trajectory (ref. stable low)" = 1:5, "Network diversity" = 6:7,
                             "Diversity (WE) × mobility" = 8:12, "Diversity (BE) × mobility" = 13:17),
               custom.gof.rows = list("LR test trajectory × diversity (BE)" = c("", fmt_lr(lr_be_p)),
                                      "LR test trajectory × diversity (WE), net of BE" = c("", fmt_lr(lr_we_p))),
               include.aic = FALSE, include.loglik = FALSE)
print(do.call(screenreg, args_p))
do.call(htmlreg, c(args_p, list(
  file = here::here("other analysis/output/tables/table_study2_paper_traj_we_be.html"), caption.above = TRUE,
  caption = "Market justice preferences: paper 2 mobility trajectories (ISCO 3 tiers, NEET collapsed) interacted with network diversity within and between",
  custom.note = paste0("%stars. Weighted multilevel models (REML), random intercept by respondent. Dependent variable: market justice ",
                       "preferences (z-score). WE = within, BE = between. Upward and Downward include moves into and out of NEET (paper coding). ",
                       "Controls: sex, age, parental education, migration background, partner (WE, BE), wave."),
  css.td = "padding-left: 4px; padding-right: 4px;",
  css.th = "font-weight: bold; text-align: center; padding-left: 4px; padding-right: 4px;")))
cat("\nAME of network diversity (WE) by trajectory, paper coding: M4 vs M5\n")
print(ame_by_traj(m4_p, xp2$traj) %>% select(traj, ame_M4 = ame, se_M4 = se) %>%
        left_join(ame_by_traj(m5_p, xp2$traj) %>% select(traj, ame_M5 = ame, se_M5 = se, p_M5 = p), by = "traj") %>%
        left_join(xp2 %>% filter(!duplicated(id)) %>% count(traj = as.character(traj), name = "n"), by = "traj") %>%
        mutate(across(c(ame_M4, se_M4, ame_M5, se_M5), ~ round(.x, 3)), p_M5 = signif(p_M5, 2)), row.names = FALSE)

# =============================================================================
# Three-way interaction: trajectory x diversity (WE) x diversity (BE)
# -----------------------------------------------------------------------------
# If the within slope of a trajectory reflects the level of diversity of its
# members, letting the within slope depend on the level (and differ by
# trajectory) should change it. Diversity (BE) is centred at the sample mean
# (gm_c), so trajectory x WE terms are within slopes at the average level.
# The AME of a trajectory is evaluated at the mean level of its own members.
# M6: traj * diversityclass_gc * gm_c. Compared with M5 (WE and BE two-way).
# =============================================================================
three_way <- function(dat, ref_label, file, caption) {
  dat$gm_c <- dat$diversityclass_gm - mean(dat$diversityclass_gm)
  m5 <- fit("traj * diversityclass_gc + traj * gm_c", dat)
  m6 <- fit("traj * diversityclass_gc * gm_c", dat)
  lr <- suppressMessages(anova(m5, m6, refit = TRUE))
  cat("\n", caption, ": three-way terms and WE x BE (M6 vs M5): ", fmt_lr(lr), "\n", sep = "")
  b5 <- fixef(m5); V5 <- as.matrix(vcov(m5)); b6 <- fixef(m6); V6 <- as.matrix(vcov(m6))
  grp_level <- dat %>% group_by(traj) %>% summarise(lvl = mean(gm_c), n = n_distinct(id), .groups = "drop")
  slope <- function(b, V, k, lvl) {
    L <- setNames(rep(0, length(b)), names(b)); L["diversityclass_gc"] <- 1
    if ("diversityclass_gc:gm_c" %in% names(b)) L["diversityclass_gc:gm_c"] <- lvl
    ik <- paste0("traj", k, ":diversityclass_gc"); if (ik %in% names(b)) L[ik] <- 1
    ik3 <- paste0("traj", k, ":diversityclass_gc:gm_c"); if (ik3 %in% names(b)) L[ik3] <- lvl
    c(sum(L * b), sqrt(drop(t(L) %*% V %*% L)))
  }
  out <- bind_rows(lapply(seq_len(nrow(grp_level)), function(i) {
    k <- as.character(grp_level$traj[i]); lv <- grp_level$lvl[i]
    s5 <- slope(b5, V5, k, 0); s6 <- slope(b6, V6, k, lv); s6m <- slope(b6, V6, k, 0)
    data.frame(traj = k, n = grp_level$n[i], level = round(lv, 2),
               M5 = sprintf("%.3f (%.3f)", s5[1], s5[2]),
               M6_own_level = sprintf("%.3f (%.3f)", s6[1], s6[2]),
               M6_avg_level = sprintf("%.3f (%.3f)", s6m[1], s6m[2]))
  })) %>% filter(traj != "Single observation")
  print(out, row.names = FALSE)
  s6 <- summary(m6)$coefficients; tw <- s6[grepl(":diversityclass_gc:gm_c$|^diversityclass_gc:gm_c$", rownames(s6)), 1:3, drop = FALSE]
  cat("Three-way terms (traj x WE x BE) and WE x BE:\n"); print(round(tw, 3))
  writeLines(c("<html><head><style>table{font-size:12px;border-collapse:collapse}th,td{padding:1px 5px}</style></head><body>",
               knitr::kable(out, format = "html", align = "lrrrrr",
                            col.names = c("Trajectory", "n", "Mean diversity (BE, centred)", "AME WE, M5", "AME WE, M6 at own level", "AME WE, M6 at average level"),
                            caption = paste0(caption, ": AME of network diversity (WE) with and without the trajectory x WE x BE interaction. LR test M6 vs M5: ", fmt_lr(lr))),
               "</body></html>"), here::here(file))
  invisible(list(m5 = m5, m6 = m6, out = out))
}
tw_isco  <- three_way(x_isco, "Stable: low tier", "other analysis/output/tables/table_study2_isco3_neet_threeway.html", "ISCO 3 tiers, NEET disaggregated")
tw_paper <- three_way(xp2, "Stable: low", "other analysis/output/tables/table_study2_paper_traj_threeway.html", "Paper 2 trajectory, NEET collapsed")

# =============================================================================
# Trajectory x diversity (WE) x high vs low diversity (BE, median split)
# -----------------------------------------------------------------------------
# be_high = 1 if the respondent's mean diversity is at or above the median of
# respondents (median across persons, not observations). M7: traj * WE * be_high,
# with the continuous diversity (BE) as control. The AME of WE is reported for
# each trajectory in the low and high groups, with the difference (high - low).
# =============================================================================
split_be <- function(dat, caption, file) {
  med <- median(dat$diversityclass_gm[!duplicated(dat$id)])
  dat$be_high <- as.numeric(dat$diversityclass_gm >= med)
  m7 <- fit("traj * diversityclass_gc * be_high + diversityclass_gm", dat)
  m7r <- fit("traj * diversityclass_gc + diversityclass_gc * be_high + traj * be_high + diversityclass_gm", dat)
  lr <- suppressMessages(anova(m7r, m7, refit = TRUE))
  cat("\n", caption, ": median of person-mean diversity = ", round(med, 3),
      "; trajectory x WE x high BE (joint): ", fmt_lr(lr), "\n", sep = "")
  b <- fixef(m7); V <- as.matrix(vcov(m7)); nm <- names(b)
  slope_L <- function(k, hi) {
    L <- setNames(rep(0, length(b)), nm); L["diversityclass_gc"] <- 1
    if (hi) L["diversityclass_gc:be_high"] <- 1
    ik <- paste0("traj", k, ":diversityclass_gc"); if (ik %in% nm) L[ik] <- 1
    ik3 <- paste0("traj", k, ":diversityclass_gc:be_high"); if (hi && ik3 %in% nm) L[ik3] <- 1
    L
  }
  est <- function(L) { e <- sum(L * b, na.rm = TRUE); s <- sqrt(drop(t(L) %*% V %*% L)); c(e, s, 2 * pnorm(-abs(e / s))) }
  stars <- function(p) ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .1, "+", ""))))
  cnt <- dat %>% filter(!duplicated(id)) %>% count(traj, be_high) %>% tidyr::pivot_wider(names_from = be_high, values_from = n, values_fill = 0)
  out <- bind_rows(lapply(levels(droplevels(dat$traj)), function(k) {
    lo <- est(slope_L(k, FALSE)); hi <- est(slope_L(k, TRUE)); df <- est(slope_L(k, TRUE) - slope_L(k, FALSE))
    data.frame(traj = k, n_low = cnt$`0`[cnt$traj == k], n_high = cnt$`1`[cnt$traj == k],
               AME_low = sprintf("%.3f%s (%.3f)", lo[1], stars(lo[3]), lo[2]),
               AME_high = sprintf("%.3f%s (%.3f)", hi[1], stars(hi[3]), hi[2]),
               diff_high_low = sprintf("%.3f%s (%.3f)", df[1], stars(df[3]), df[2]))
  })) %>% filter(traj != "Single observation")
  print(out, row.names = FALSE)
  writeLines(c("<html><head><style>table{font-size:12px;border-collapse:collapse}th,td{padding:1px 5px}</style></head><body>",
               knitr::kable(out, format = "html", align = "lrrrrr",
                            col.names = c("Trajectory", "n low BE", "n high BE", "AME WE, low BE", "AME WE, high BE", "Difference (high - low)"),
                            caption = paste0(caption, ": AME of network diversity (WE) by trajectory, for respondents below and above the median ",
                                             "of person-mean diversity (BE). Joint test trajectory x WE x high BE: ", fmt_lr(lr),
                                             ". + p<0.1, * p<0.05, ** p<0.01, *** p<0.001.")),
               "</body></html>"), here::here(file))
  invisible(list(m7 = m7, out = out))
}
sp_isco  <- split_be(x_isco, "ISCO 3 tiers, NEET disaggregated", "other analysis/output/tables/table_study2_isco3_neet_be_split.html")
sp_paper <- split_be(xp2, "Paper 2 trajectory, NEET collapsed", "other analysis/output/tables/table_study2_paper_traj_be_split.html")
