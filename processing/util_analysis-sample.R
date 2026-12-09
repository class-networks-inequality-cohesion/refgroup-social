# util_analysis-sample.R
# Builds the paper's analytic sample (paneldata137) and indices from the panels created in
# proc_prep_03_analytic-panel.Rmd. Reads input/data/proc/analytic_panel_*.RData. Writes nothing.
# Sourced by proc_analysis_01_descriptives.Rmd and proc_analysis_02_main-models.Rmd.

pacman::p_load(dplyr, tidyr, purrr, sjmisc, lme4, plm, panelr, estimatr, ordinal, 
               marginaleffects, MLMusingR, correlation, 
               ggplot2, ggExtra, ggalluvial, ggtext, sjPlot, broom, 
               texreg, knitr, kableExtra, vtable)
load(file = here::here("input/data/proc/analytic_panel_listwise.RData"));paneldata137 <- paneldata
load(file = here::here("input/data/proc/analytic_panel_na.RData")); paneldata <- df1 

militares<- paneldata137 %>% filter(isco08_1lvl=="0000")
# Select variables for analysis
paneldata137 <- paneldata137 %>% 
  filter(!id %in% militares$id) %>%
  select(id,time,
         market,just_educ,just_salud,just_pension, # full information on Y
         n_total,isei_avg,entropy_contacts,know_total,crossclass,strong_tie, # full information on X
         sex,age,parenteducw1,migrationw1,isco_father,partner, # Controls
         isei_c,isco03_neet, # Rs occupation (O)
         mobility_cat_adj_isco3,mobility_cat_unadj,mobility_cat_adj_isco3b,mobility_cat_adj_isco3c,mobility_cat_adj_isco3d,mobility_cat_adj_egp3,moves, # Mobility (s)
         ponderador02,weights1,atricion) %>% 
  na.omit()
# Network diversity for longitudinal analysis
select(data.frame(paneldata137),"entropy_contacts","know_total","crossclass") %>% 
  correlation::correlation() %>% summary(digits=3) 

skimr::skim(select(data.frame(paneldata137),"entropy_contacts","know_total","crossclass") )

pca_fit_v10 <- 
  psych::pca(r = as.data.frame(paneldata137) %>% 
                     select("entropy_contacts","know_total","crossclass"),
                   nfactors = 1,rotate = "oblimin",scores = T,missing = T, 
                   cor = "cor",weight = paneldata137$ponderador02)
paneldata137$diversityclass <- as.numeric(pca_fit_v10$scores)

paneldata137$mobility_profile <-car::recode(
  paneldata137$mobility_cat_adj_isco3,
  "c('Downward (Any to NEET)',
    'Downward (H to L)',
    'Downward (H to M)',
    'Downward (M to L)') = 'Downward';
  c('Upward (L to H)',
    'Upward (L to M)',
    'Upward (M to H)',
    'Upward (NEET to Any)') = 'Upward'
  "
);paneldata137$mobility_profile <- relevel(paneldata137$mobility_profile,ref = "Stable: low")

paneldata137$isei_c <- car::Recode(paneldata137$isei_c,"0=10")
paneldata137$parenteducw1 <- factor(paneldata137$parenteducw1,ordered = F)
paneldata137$migrationw1 <- factor(paneldata137$migrationw1,ordered = F)

paneldata137$time<- car::recode(paneldata137$time,recodes = "3=2;7=3")
paneldata137 <- paneldata137 %>% group_by(id) %>% mutate(n_obs=n())

normalize <- function(x) {
  return ((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
}

paneldata137$know_total_norm<- normalize(paneldata137$know_total)
paneldata137$crossclass_norm<- normalize(paneldata137$crossclass)
paneldata137$diversitynml<- as.numeric((paneldata137$know_total_norm+paneldata137$entropy_contacts+paneldata137$crossclass_norm)/3)
summary(paneldata137$diversitynml)
