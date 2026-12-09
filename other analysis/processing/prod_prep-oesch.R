# =============================================================================
# Oesch class scheme (8 classes) and vertical / horizontal mobility trajectories
# -----------------------------------------------------------------------------
# Reads elsoc_long_clean.RData (elsoc_long) and writes:
#   other analysis/input/data/proc/elsoc_oesch.RData
#     oesch_long : person-wave (waves 1, 3, 5, 7) with the class in each wave
#     oesch_traj : person-level trajectories
#     oesch_diag : diagnostic tables (cell sizes, crosswalk check, validation)
#
# Data constraints in ELSOC
#   - Occupation (m03, coded to ISCO) is only asked in waves 1, 3, 5 and 7
#     (2016, 2018, 2021, 2023). Wave 1 is coded in ISCO-88, waves 3/5/7 in
#     ISCO-08. Everything is harmonised to ISCO-88
#     (isco88res_3: ISCO-08 -> ISCO-88 crosswalk + manual repairs, section 1),
#     the version Oesch's scheme was designed for. A check against the native
#     ISCO-08 coding (isco08_to_oesch) is reported in oesch_diag$crosswalk.
#   - Employment relation: m07 (1-3 employees, 4 employer, 5 own-account,
#     6 unpaid family worker, 7 domestic service).
#   - Number of employees: ELSOC has no direct question. For employers the
#     number of people supervised (m06) is used, and firm size (m05) when m06
#     is 0 or missing.
#
# Oesch (2006) 16 classes = 4 work logics x 4 skill/hierarchy levels.
# 8 classes = 4 work logics x 2 levels:
#                      Independent        Technical        Organizational    Interpersonal
#   Upper (prof/mgr)   SE prof + large    Technical        (Associate)       Socio-cultural
#                      employers (1)      (semi-)prof (3)  managers (5)      (semi-)prof (7)
#   Lower (workers)    Small business     Production       Clerks (6)        Service
#                      owners (2)         workers (4)                        workers (8)
#
# Terminology
#   row   : vertical level of the 8-class scheme (upper row = professionals and
#           managers; lower row = workers and small business owners)
#   level : vertical level of the 3-level version (Oesch 16 classes):
#           high   = large employers, self-employed professionals, technical
#                    experts, higher-grade managers, socio-cultural
#                    professionals (Oesch-5 higher-grade service class)
#           middle = semi-professionals and clerks: technicians, lower-grade
#                    managers and administrators, socio-cultural
#                    semi-professionals, skilled and unskilled clerks
#           low    = small business owners, production workers (skilled and
#                    low-skilled manual), service workers (skilled and
#                    low-skilled service)
#   logic : work logic, the horizontal dimension (independent, technical,
#           organizational, interpersonal)
#   out of paid work (NEET): no occupation and m02 4-9, split into retired
#           (m02 5), unemployed (m02 6) and other (students 4, domestic work 7,
#           sick or disabled 8, inactive 9)
#
# Positions built from it (per wave):
#   vert2 / pos_v2 : rows of the 8-class scheme, or out-of-work status
#   vert3 / pos_v3 : 3 levels, or out-of-work status
#   logic          : work logic (only for people with an occupation)
#   oow            : out-of-work status (retired, unemployed, other)
#
# Trajectories (person-level, waves 1, 3, 5, 7):
#   First vs last observed position, with the 75% rule: with >= 3
#   observations and >= 75% of them in the same position the person is
#   stable in that position. A trajectory needs at least 2 observed
#   positions; people observed once get NA.
#   Moves into or out of paid work are NOT upward or downward mobility: they
#   are "Entry into paid work" and "Exit from paid work". People out of paid
#   work at both ends are stable by out-of-work status (retired, unemployed);
#   the rest (other statuses, or different statuses at each end) are "Stable:
#   out of work, other/mixed".
#   traj_v2 / prof_v2 : rows + out of work       detailed (origin/destination of
#                                                entries and exits) / collapsed
#   traj_v3 / prof_v3 : levels + out of work     detailed / collapsed (upward
#                                                = to a higher level, downward =
#                                                to a lower level)
#   prof_vocc         : rows only, waves with an occupation only
#   traj_c3 / prof_c3 : 3 Oesch classes + out of work (working class < lower-middle
#                       class < upper-middle class; Oesch 2006, Table 3: lower-middle
#                       = semi-professionals and associate managers + small business
#                       owners; working = skilled and low-skilled workers, incl. clerks)
#   prof_c3occ        : 3 Oesch classes, waves with an occupation only
#   prof_v2A / prof_v3A / prof_c3A : Rule A, entries and exits split into definitive entry,
#                       definitive exit and intermittent (m02 in all 7 waves, section 5b)
#   traj_v3occ / prof_v3occ : levels only, waves with an occupation only
#   traj_h  / prof_h  : stable by logic or change of logic, waves with an
#                       occupation only
#   traj_vh / prof_vh : rows and logics at once (8-class, waves with an
#                       occupation only)
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, tidyr, DIGCLASS, car)

# -----------------------------------------------------------------------------
# 1. ISCO-88 codes with manual repairs
# -----------------------------------------------------------------------------
# isco88res_3 (built in prod_prep-micro.Rmd) is the respondent's ISCO-88 code:
# the native code in wave 1 and the ISCO-08 -> ISCO-88 crosswalk in waves
# 3/5/7. Two repairs: (a) occupations without a code are coded by hand from the
# open text (m03); (b) codes that do not exist in ISCO-88 are recoded to the
# closest valid code.
load(here::here("input/data/proc/elsoc_long_clean.RData"))      # elsoc_long
dfreg <- as.data.frame(elsoc_long)

# (a) open text of m03 coded by hand
{dfreg$isco_replace <- car::recode(dfreg$m03, "
'Operador de maquina pesada'=8332; 'Particular'=9999; 'Administracion'=3431;
'No sabe'=9999; 'No responde'=9999;
'Realiza capacitaciones a poblacion en general'=2359; 'Consultor'=2419;
'Independiente'=9999; 'Abastecedor'=9333;
'Supervisor de aislaciones termicas'=3122; 'Operador vial'=8332;
'Manualidades'=7318; 'Tecnico en educacion diferencial'=3320;
'Logistica'=4323; 'Tecnico en alimentos'=3142;
'Planificadora de mantenimiento'=3122; 'Jefe zonal de insumos agricolas'=1221;
'Trabajador independiente'=9999; 'Ingeniero en prevension de riesgo'=2149;
'Empresa de reciclaje'=9611; 'Rentista'=9999; 'Supervisor de audiores'=1221;
'Jefe de laboratorio'=1229; 'Obrero'=9329; 'Obrero calificado'=7219;
'Recaudadora en servicio de agua potable rural'=4211;
'Fabrica cosméticos naturales'=8229; 'Ventas online de todo tipo de cosas'=5220;
'Reparación de ropa'=7433;
'Buzo comercial, supervisor de buzos manda a los buzos realicen su trabajo en un barco 30 días y 30 días libres.'=8340;
'Asistente de operaciones del rubro acuícola cultivo de salmones'=6151;
'Trabajador por cuenta propia ,mantención de computadores y gasfitería'=7230;
'Coordinación de operaciones terrestres coordina el combustible y los embarques supervisor, despachador de vuelos'=3154;
'Asistente de parvulos'=5131; 'Educadora de parvulo'=2342;
'Tecnico educacion parvularia'=5131;
'Jefe de mantencion , esta acargo de personal de mantenimiento de maquinaria industriales en planta ganadora de frutas'=3122;
'Prevencion de riegos, capacitacion deseguridad'=2149; 'Odontologa'=2222;
'Tecnico en parvulos, educa a ninnos menores'=5131; 'Consultor ambiental'=2143;
'Ingeniero en prevencion de riesgo supervisa personal en planta'=2149;
'Nutricionista,en consultorios publico'=3222;
'Kinesiologa hace terapias de rehabilitacion en los hogares.... como ejercicios para recuperar los desgarros, contracturas y lesiones muscululares.'=3226;
'Auxiliar de parvulos'=5131; 'Tecnico en parvulos'=5131;
'Asistente de parvulos en jardin particular. Cuida a los ninnos bajo su cuidado ( comida, aseo personal, muda, etc)'=5131;
'Kinesiologo'=3226; 'Ingeniero en prevencion de riegos y medio ambiente'=2149;
'Tecnico en odontologia en sala de esterilizacion del cesfam. prepara y esteriliza el instrumental dental'=3226;
'Dentista'=2222; 'Nutricionista'=3222; 'Laboratorista dental'=7220;
'Asistente de educadora en aula'=5131;
'Tecnico diferencial, trabaja con ninnos con dificultadesbe aprendizaje'=3320;
'Quimico farmaceutico'=2223;
'Trabaja independiente'=9999;
'Practicante'=9999;
'Proempleos'=999;
'Asistente de parvulos en un colegio'=5131;
'No sabe/no reponde'=9999;
'Asistente de parvulo en colegio'=5131;
'Dentista endodoncia'=2222;
'Tecnico parvulos'=5131;
'Kinesiologa'=3226;
'Educadora de parvulos'=2342;
'Tecnico parvularia'=5131;
'Asistente de parvulos jardin infantil municipal'=5131;
'Tecnico en educacion parvularia'=5131;
'Tecnico en parvulos jardin infantil'=5131;
'Administrativo de la municipalidad en area de rehabilitacion kinesiologia (discspacidad)'=4115;
'Realiza clases y tratamientos de terapias complementarias.'=3226;
'Asistente de parvulos sala cuna'=5131;
'Ingeniero en prevencion de riesgos'=2149;
'Encargado de operaciones de seguridad.'=2139;
else = NA
")}
dfreg$isco_replace <- as.character(dfreg$isco_replace)
dfreg$isco88res_3  <- ifelse(is.na(dfreg$isco88res_3), yes = dfreg$isco_replace, no = dfreg$isco88res_3)

# (b) codes that do not exist in ISCO-88
dfreg$isco88res_3 <- car::recode(dfreg$isco88res_3, "
  3452 = 3471;
  1252 = 1221;
  5164 = 5163;
  9999:9988:9955 = 9999;
  7318 = 7330;
  4323 = 4133;
  9611 = 9161;
  9329 = 9329;
  7219 = 7213;
  3154 = 3144;
  2342 = 2320")
d <- dfreg
rm(dfreg)

d <- d %>%
  filter(ola %in% c(1, 3, 5, 7)) %>%
  mutate(isco88 = as.character(isco88res_3),
         isco88 = ifelse(isco88 %in% c("9999", "9988", "9955", "999"), NA, isco88))

# -----------------------------------------------------------------------------
# 2. Employment status and number of employees (Oesch's ESS rules)
# -----------------------------------------------------------------------------
#   employee      : m07 1, 2, 3, 7  (or m07 missing and working, m02 1-3)
#   self-employed : m07 4, 5, 6     (unpaid family workers = self-employed
#                                    without employees, as in Oesch's ESS code)
#   n_employees   : own-account (5) and family workers (6) -> 0
#                   employers (4) -> people supervised (m06) if >= 1; otherwise
#                   firm size (m05): 1-9 persons -> small (1 to 9 employees),
#                   10+ persons -> large (10+); if both missing -> small (modal)
firm_cat <- function(m05) dplyr::case_when(m05 %in% 1:3 ~ 5, m05 %in% 4:6 ~ 10, TRUE ~ NA_real_)

d <- d %>%
  mutate(
    working       = m02 %in% 1:3,
    self_employed = case_when(m07 %in% c(1, 2, 3, 7) ~ 0,
                              m07 %in% c(4, 5, 6)    ~ 1,
                              is.na(m07) & !is.na(isco88) ~ 0,
                              TRUE ~ NA_real_),
    n_employees = case_when(
      self_employed == 0                    ~ 0,
      m07 %in% c(5, 6)                      ~ 0,
      m07 == 4 & !is.na(m06) & m06 >= 1     ~ as.numeric(m06),
      m07 == 4 & !is.na(firm_cat(m05))      ~ firm_cat(m05),
      m07 == 4                              ~ 1,
      TRUE ~ NA_real_),
    # Armed forces (ISCO-88 0110) have no Oesch class in DIGCLASS: left as NA.
    armed_forces = isco88 %in% c("0110", "110"))

# -----------------------------------------------------------------------------
# 3. Oesch 16, 8 and 5 classes
# -----------------------------------------------------------------------------
strip <- function(x) gsub("'", "", as.character(x))
lv16 <- c("Large employers", "Self-employed professionals",
          "Small business owners with employees", "Small business owners without employees",
          "Technical experts", "Technicians", "Skilled manual", "Low-skilled manual",
          "Higher-grade managers and administrators", "Lower-grade managers and administrators",
          "Skilled clerks", "Unskilled clerks",
          "Socio-cultural professionals", "Socio-cultural semi-professionals",
          "Skilled service", "Low-skilled service")
lv8  <- c("Self-employed professionals and large employers", "Small business owners",
          "Technical (semi-)professionals", "Production workers",
          "(Associate) managers", "Clerks",
          "Socio-cultural (semi-)professionals", "Service workers")

d <- d %>%
  mutate(
    oesch16 = strip(suppressMessages(suppressWarnings(
      isco88_to_oesch(isco88, self_employed, n_employees, n_classes = 16, label = TRUE)))),
    oesch8  = strip(suppressMessages(suppressWarnings(
      isco88_to_oesch(isco88, self_employed, n_employees, n_classes = 8, label = TRUE)))),
    oesch5  = strip(suppressMessages(suppressWarnings(
      isco88_to_oesch(isco88, self_employed, n_employees, n_classes = 5, label = TRUE)))))

# NEET: no occupation and out of paid work (m02 4-9), same rule as isco03_neet
d <- d %>%
  mutate(neet = is.na(oesch8) & !armed_forces & m02 %in% 4:9)

# Check: the 8-class scheme is the collapse of the 16-class scheme
map16_8 <- setNames(lv8[c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8)], lv16)
stopifnot(all(is.na(d$oesch16) == is.na(d$oesch8)),
          all(map16_8[d$oesch16[!is.na(d$oesch16)]] == d$oesch8[!is.na(d$oesch8)]))

# -----------------------------------------------------------------------------
# 4. Vertical and horizontal position in each wave
# -----------------------------------------------------------------------------
logic_of <- setNames(rep(c("Independent", "Technical", "Organizational", "Interpersonal"), each = 4), lv16)
upper16  <- lv16[c(1, 2, 5, 6, 9, 10, 13, 14)]   # upper row of the 8-class scheme
higher16 <- lv16[c(1, 2, 5, 9, 13)]              # high level (Oesch-5 higher-grade service class)
middle16 <- lv16[c(6, 10, 14, 11, 12)]           # middle level: semi-professionals and clerks
# Oesch 3 classes (Oesch, 2006, Table 3, collapsed): upper-middle = Oesch-5 class 1; lower-middle =
# semi-professionals and associate managers (Oesch-5 class 2) + small business owners; working class = skilled
# and low-skilled workers (manual, service, clerks)
lowmid16 <- lv16[c(6, 10, 14, 3, 4)]

d <- d %>%
  mutate(
    oesch8 = factor(ifelse(neet, "NEET", oesch8), levels = c(lv8, "NEET")),
    oesch16 = factor(ifelse(neet, "NEET", oesch16), levels = c(lv16, "NEET")),
    oesch5  = factor(ifelse(neet, "NEET", oesch5),
                     levels = c("Higher-grade service class", "Lower-grade service class",
                                "Small business owners", "Skilled workers", "Unskilled workers", "NEET")),
    # numeric ranks: 1 = NEET, then low to high
    vert2 = case_when(neet ~ 1,
                      oesch16 %in% upper16 ~ 3,
                      !is.na(oesch16) ~ 2),
    vert3 = case_when(neet ~ 1,
                      oesch16 %in% higher16 ~ 4,
                      oesch16 %in% middle16 ~ 3,
                      !is.na(oesch16) ~ 2),
    logic = factor(unname(logic_of[as.character(oesch16)]),
                   levels = c("Independent", "Technical", "Organizational", "Interpersonal")),
    # out-of-work status
    oow = factor(case_when(neet & m02 == 5 ~ "retired",
                           neet & m02 == 6 ~ "unemployed",
                           neet ~ "other"), levels = c("retired", "unemployed", "other")),
    # position: occupational row / level, or out-of-work status
    pos_v2 = ifelse(neet, as.character(oow), c(NA, "lower", "upper")[vert2]),
    pos_v3 = ifelse(neet, as.character(oow), c(NA, "low", "middle", "high")[vert3]),
    # 3 Oesch classes (working < lower-middle < upper-middle)
    pos_c3 = ifelse(neet, as.character(oow),
                    ifelse(oesch16 %in% higher16, "upper-middle", ifelse(oesch16 %in% lowmid16, "lower-middle",
                           ifelse(is.na(oesch16), NA, "working")))))

oesch_long <- d %>%
  transmute(id = idencuesta, ola, muestra, m02, working, m07, m06, m05, isco88, self_employed, n_employees,
            armed_forces, neet, oow, oesch16, oesch8, oesch5, vert2, vert3, pos_v2, pos_v3, pos_c3, logic,
            isei = isei08res, educ, inc_ind)

# -----------------------------------------------------------------------------
# 5. Trajectories
# -----------------------------------------------------------------------------
# 75% rule (corrected): >= 3 observations and >= 75% in one position -> stable
modal75 <- function(v) {
  if (length(v) < 3) return(NA)
  tb <- table(v); if (max(tb) / length(v) >= 0.75) return(names(tb)[which.max(tb)])
  NA
}

# Vertical with out-of-work statuses, first-last.
#   p      : position in each wave (occupational row/level, or retired /
#            unemployed / other)
#   occ    : occupational positions from low to high
#   unit   : "row" or "level", used in the labels
# Entries into and exits from paid work are not vertical mobility. Out of paid
# work at both ends -> stable by status if the same status, otherwise
# "other/mixed". Detailed labels keep the origin of entries and the
# destination of exits.
oow_lv <- c("retired", "unemployed", "other")
oow_to <- c(retired = "retirement", unemployed = "unemployment", other = "other out of work")
stable_lab <- function(x, unit) {
  if (x == "retired") return("Stable: retired")
  if (x == "unemployed") return("Stable: unemployed")
  if (x == "other") return("Stable: out of work, other/mixed")
  paste0("Stable: ", x, " ", unit)
}
vert_traj <- function(p, occ, unit) {
  p <- p[!is.na(p)]
  if (length(p) < 2) return(NA_character_)
  m <- modal75(p); if (!is.na(m)) return(stable_lab(m, unit))
  f <- p[1]; l <- p[length(p)]
  if (f == l) return(stable_lab(f, unit))
  if (f %in% oow_lv && l %in% oow_lv) return("Stable: out of work, other/mixed")
  if (f %in% oow_lv) return(paste0("Entry into paid work (from ", oow_to[[f]], ")"))
  if (l %in% oow_lv) return(paste0("Exit from paid work (to ", oow_to[[l]], ")"))
  up <- match(l, occ) > match(f, occ)
  paste0(if (up) "Upward (" else "Downward (", f, " to ", l, " ", unit, ")")
}
collapse_v <- function(x) dplyr::case_when(grepl("^Entry", x) ~ "Entry into paid work",
                                           grepl("^Exit", x)  ~ "Exit from paid work",
                                           grepl("^Upward .* level\\)$", x)   ~ "Upward (to a higher level)",
                                           grepl("^Downward .* level\\)$", x) ~ "Downward (to a lower level)",
                                           grepl("^Upward .* class\\)$", x)   ~ "Upward (to a higher class)",
                                           grepl("^Downward .* class\\)$", x) ~ "Downward (to a lower class)",
                                           TRUE ~ x)
lv_prof_v3 <- c("Stable: low level", "Stable: middle level", "Stable: high level",
                "Upward (to a higher level)", "Downward (to a lower level)",
                "Entry into paid work", "Exit from paid work",
                "Stable: retired", "Stable: unemployed", "Stable: out of work, other/mixed")
# occupation-only versions (waves out of paid work are dropped before applying the rule)
lv_prof_vocc   <- c("Stable: lower row", "Stable: upper row", "Upward (lower to upper row)", "Downward (upper to lower row)")
lv_prof_v3occ  <- lv_prof_v3[1:5]
lv_prof_c3 <- c("Stable: working class", "Stable: lower-middle class", "Stable: upper-middle class",
                "Upward (to a higher class)", "Downward (to a lower class)",
                "Entry into paid work", "Exit from paid work",
                "Stable: retired", "Stable: unemployed", "Stable: out of work, other/mixed")
lv_prof_c3occ <- lv_prof_c3[1:5]
lv_traj_v2 <- c("Stable: lower row", "Stable: upper row", "Upward (lower to upper row)", "Downward (upper to lower row)",
                "Entry into paid work", "Exit from paid work",
                "Stable: retired", "Stable: unemployed", "Stable: out of work, other/mixed")
lv_traj_v3 <- c("Stable: low level", "Stable: middle level", "Stable: high level",
                "Upward (low to middle level)", "Upward (low to high level)", "Upward (middle to high level)",
                "Downward (middle to low level)", "Downward (high to low level)", "Downward (high to middle level)",
                "Entry into paid work", "Exit from paid work",
                "Stable: retired", "Stable: unemployed", "Stable: out of work, other/mixed")

# Horizontal, first-last on the waves with an occupation
horiz_traj <- function(v) {
  v <- tolower(as.character(v[!is.na(v)]))
  if (length(v) < 2) return(NA_character_)
  m <- modal75(v); if (!is.na(m)) return(paste0("Stable: ", m, " logic"))
  f <- v[1]; l <- v[length(v)]
  if (f == l) return(paste0("Stable: ", f, " logic"))
  paste0("From ", f, " to ", l, " logic")
}
collapse_h <- function(x) dplyr::case_when(is.na(x) ~ NA_character_,
                                           grepl("^Stable", x) ~ x,
                                           grepl("independent", x) ~ "Change of logic: into/out of self-employment",
                                           TRUE ~ "Change of logic: between employee logics")
lv_prof_h <- c("Stable: technical logic", "Stable: interpersonal logic", "Stable: organizational logic",
               "Stable: independent logic", "Change of logic")
lv_traj_h <- c(lv_prof_h[1:4], "Change of logic: between employee logics", "Change of logic: into/out of self-employment")

# Rows and logics at once, on the 8 classes (waves with an occupation)
row_of   <- setNames(rep(c(2, 1), 4), lv8)        # 2 = upper row, 1 = lower row
logic8   <- setNames(rep(c("Independent", "Technical", "Organizational", "Interpersonal"), each = 2), lv8)
lv_traj_vh <- c("Immobile: same row and logic", "Horizontal only: same row, other logic",
                "Vertical only: up a row, same logic", "Vertical only: down a row, same logic",
                "Vertical + horizontal: up a row, other logic", "Vertical + horizontal: down a row, other logic")
lv_prof_vh <- c("Immobile: same row and logic", "Horizontal only: same row, other logic",
                "Vertical only: other row, same logic", "Vertical + horizontal: other row and logic")
joint_traj <- function(v) {
  v <- as.character(v[!is.na(v) & v != "NEET"])
  if (length(v) < 2) return(NA_character_)
  if (!is.na(modal75(v))) return(lv_traj_vh[1])
  f <- v[1]; l <- v[length(v)]
  if (f == l) return(lv_traj_vh[1])
  dv <- row_of[[l]] - row_of[[f]]; dh <- logic8[[l]] != logic8[[f]]
  if (dv == 0) return(lv_traj_vh[2])
  if (!dh) return(if (dv > 0) lv_traj_vh[3] else lv_traj_vh[4])
  if (dv > 0) lv_traj_vh[5] else lv_traj_vh[6]
}

seq_code <- c(lower = "L", upper = "U", low = "L", middle = "M", high = "H", retired = "R", unemployed = "X", other = "O")

oesch_traj <- oesch_long %>%
  arrange(id, ola) %>%
  group_by(id) %>%
  summarise(
    n_obs_pos = sum(!is.na(pos_v2)),
    n_obs_occ = sum(!is.na(logic)),
    seq_v2 = paste(ifelse(is.na(pos_v2), "_", seq_code[pos_v2]), collapse = "-"),
    seq_v3 = paste(ifelse(is.na(pos_v3), "_", seq_code[pos_v3]), collapse = "-"),
    seq_h  = paste(ifelse(is.na(logic), ifelse(neet, "N", "_"), c("I", "T", "O", "S")[as.integer(logic)]), collapse = "-"),
    traj_v2 = vert_traj(pos_v2, c("lower", "upper"), "row"),
    traj_v3 = vert_traj(pos_v3, c("low", "middle", "high"), "level"),
    traj_v2occ = vert_traj(pos_v2[!neet], c("lower", "upper"), "row"),
    traj_v3occ = vert_traj(pos_v3[!neet], c("low", "middle", "high"), "level"),
    traj_c3 = vert_traj(pos_c3, c("working", "lower-middle", "upper-middle"), "class"),
    traj_c3occ = vert_traj(pos_c3[!neet], c("working", "lower-middle", "upper-middle"), "class"),
    traj_h_detail = horiz_traj(logic),
    traj_vh = joint_traj(oesch8),
    first_oesch8 = as.character(oesch8[!is.na(oesch8) & oesch8 != "NEET"][1]),
    last_oesch8  = as.character(rev(oesch8[!is.na(oesch8) & oesch8 != "NEET"])[1]),
    .groups = "drop") %>%
  mutate(
    first_oesch8 = ifelse(n_obs_occ >= 2, first_oesch8, NA),
    last_oesch8  = ifelse(n_obs_occ >= 2, last_oesch8, NA),
    prof_v2 = factor(collapse_v(traj_v2), levels = lv_traj_v2),
    prof_v3 = factor(collapse_v(traj_v3), levels = lv_prof_v3),
    prof_vocc  = factor(traj_v2occ, levels = lv_prof_vocc),
    prof_v3occ = factor(collapse_v(traj_v3occ), levels = lv_prof_v3occ),
    prof_c3    = factor(collapse_v(traj_c3), levels = lv_prof_c3),
    prof_c3occ = factor(collapse_v(traj_c3occ), levels = lv_prof_c3occ),
    traj_h  = factor(collapse_h(traj_h_detail), levels = lv_traj_h),
    prof_h  = factor(ifelse(grepl("^Stable", traj_h_detail), traj_h_detail,
                            ifelse(is.na(traj_h_detail), NA, "Change of logic")), levels = lv_prof_h),
    traj_vh = factor(traj_vh, levels = lv_traj_vh),
    prof_vh = factor(case_when(traj_vh == lv_traj_vh[1] ~ lv_prof_vh[1],
                               traj_vh == lv_traj_vh[2] ~ lv_prof_vh[2],
                               grepl("^Vertical only", traj_vh) ~ lv_prof_vh[3],
                               !is.na(traj_vh) ~ lv_prof_vh[4]),
                     levels = lv_prof_vh))
# Every collapsed trajectory got a defined category
stopifnot(sum(is.na(oesch_traj$prof_v2)) == sum(is.na(oesch_traj$traj_v2)),
          sum(is.na(oesch_traj$prof_v3)) == sum(is.na(oesch_traj$traj_v3)),
          sum(is.na(oesch_traj$prof_vocc))  == sum(is.na(oesch_traj$traj_v2occ)),
          sum(is.na(oesch_traj$prof_v3occ)) == sum(is.na(oesch_traj$traj_v3occ)),
          sum(is.na(oesch_traj$prof_c3)) == sum(is.na(oesch_traj$traj_c3)),
          sum(is.na(oesch_traj$prof_c3occ)) == sum(is.na(oesch_traj$traj_c3occ)),
          sum(is.na(oesch_traj$prof_h))  == sum(is.na(oesch_traj$traj_h_detail)),
          sum(is.na(oesch_traj$traj_h))  == sum(is.na(oesch_traj$traj_h_detail)))

# -----------------------------------------------------------------------------
# 5b. Labour-market pattern over the 7 waves and Rule A
# -----------------------------------------------------------------------------
# m02 (main activity) is asked in every wave, so moves into and out of paid work
# can be seen in waves 2, 4 and 6 too. Pattern over the waves with m02:
#   always working / always out of work / definitive exit (one exit, no return)
#   / definitive entry (one entry, no exit afterwards) / intermittent (several
#   moves in and out of paid work).
# Rule A: the trajectories "Entry into paid work" and "Exit from paid work"
# are split with this pattern into definitive entry, definitive exit and
# intermittent (in and out of paid work). All other categories are unchanged.
lm_pat <- as.data.frame(elsoc_long) %>%
  arrange(idencuesta, ola) %>%
  transmute(id = idencuesta, st = case_when(m02 %in% 1:3 ~ "W", m02 %in% 4:9 ~ "N")) %>%
  filter(!is.na(st)) %>%
  group_by(id) %>%
  summarise(n_waves_m02 = n(),
            n_exits   = sum(head(st == "W", -1) & tail(st == "N", -1)),
            n_entries = sum(head(st == "N", -1) & tail(st == "W", -1)),
            all_w = all(st == "W"), .groups = "drop") %>%
  mutate(lm_pattern = factor(case_when(
    n_waves_m02 < 2 ~ NA_character_,
    n_exits == 0 & n_entries == 0 & all_w ~ "Always working",
    n_exits == 0 & n_entries == 0 ~ "Always out of work",
    n_exits == 1 & n_entries == 0 ~ "Definitive exit",
    n_exits == 0 & n_entries == 1 ~ "Definitive entry",
    TRUE ~ "Intermittent"),
    levels = c("Always working", "Definitive exit", "Definitive entry", "Intermittent", "Always out of work"))) %>%
  select(id, n_exits, n_entries, lm_pattern)

ruleA <- function(prof, pattern, lv) {
  x <- as.character(prof)
  x <- dplyr::case_when(
    x %in% c("Entry into paid work", "Exit from paid work") & pattern %in% "Intermittent" ~ "Intermittent (in and out of paid work)",
    x == "Entry into paid work" ~ "Definitive entry into paid work",
    x == "Exit from paid work"  ~ "Definitive exit from paid work",
    TRUE ~ x)
  lvA <- append(setdiff(lv, c("Entry into paid work", "Exit from paid work")),
                c("Definitive entry into paid work", "Definitive exit from paid work", "Intermittent (in and out of paid work)"),
                after = which(lv == "Entry into paid work") - 1)
  factor(x, levels = lvA)
}
oesch_traj <- oesch_traj %>%
  left_join(lm_pat, by = "id") %>%
  mutate(prof_v2A = ruleA(prof_v2, lm_pattern, lv_traj_v2),
         prof_v3A = ruleA(prof_v3, lm_pattern, lv_prof_v3),
         prof_c3A = ruleA(prof_c3, lm_pattern, lv_prof_c3))
stopifnot(sum(is.na(oesch_traj$prof_v2A)) == sum(is.na(oesch_traj$prof_v2)),
          sum(is.na(oesch_traj$prof_v3A)) == sum(is.na(oesch_traj$prof_v3)))

# -----------------------------------------------------------------------------
# 6. Diagnostics
# -----------------------------------------------------------------------------
# respondents by category (all respondents, waves 1, 3, 5, 7; NA = fewer than 2 observed positions)
cnt <- function(var) { t <- table(oesch_traj[[var]], useNA = "ifany"); data.frame(cat = names(t), N = as.vector(t)) }

oesch_diag <- list()
# cross-table as a data frame with the row categories in the first column
xt <- function(t) { rn <- rownames(t); rn[is.na(rn)] <- "No class"; m <- unclass(t); dimnames(m) <- NULL
  out <- data.frame(Category = rn, m, check.names = FALSE); names(out)[-1] <- colnames(t); out }

# Class distribution by wave (person-waves)
oesch_diag$oesch8_by_wave  <- xt(table(addNA(oesch_long$oesch8), oesch_long$ola))
oesch_diag$oesch16_by_wave <- xt(table(addNA(oesch_long$oesch16), oesch_long$ola))
oesch_diag$oow_by_wave     <- xt(with(filter(oesch_long, neet), table(oow, ola)))
oesch_diag$no_class <- oesch_long %>% filter(is.na(oesch8)) %>%
  mutate(reason = case_when(armed_forces ~ "Armed forces (ISCO 0110)",
                            is.na(isco88) & working ~ "Working, no ISCO code",
                            is.na(isco88) ~ "No ISCO code, m02 missing",
                            is.na(self_employed) ~ "No employment relation",
                            TRUE ~ "Other")) %>%
  mutate(working = NULL) %>% count(reason)

# Validation of the vertical order: ISEI, tertiary education and income by class
oesch_diag$validation <- oesch_long %>% filter(!is.na(oesch16), oesch16 != "NEET") %>%
  group_by(oesch16) %>%
  summarise(n = n(), isei_mean = mean(isei, na.rm = TRUE),
            pct_tertiary = 100 * mean(as.numeric(educ) == 5, na.rm = TRUE),
            inc_median = median(inc_ind[inc_ind > 0], na.rm = TRUE), .groups = "drop") %>%
  mutate(oesch8 = unname(map16_8[as.character(oesch16)]),
         vert3 = case_when(oesch16 %in% higher16 ~ "high", oesch16 %in% middle16 ~ "middle", TRUE ~ "low"))

# Crosswalk check: native ISCO-08 (waves 3/5/7) vs harmonised ISCO-88
w <- d %>% filter(ola %in% c(3, 5, 7), !is.na(isco08res), !is.na(self_employed), !neet)
w$isco08 <- sprintf("%04d", as.integer(w$isco08res))
w$o8_native <- strip(suppressMessages(suppressWarnings(
  isco08_to_oesch(w$isco08, w$self_employed, w$n_employees, n_classes = 8, label = TRUE))))
w <- w %>% filter(!is.na(o8_native), !is.na(oesch8))
oesch_diag$crosswalk <- list(
  n = nrow(w),
  agreement_8 = mean(w$o8_native == as.character(w$oesch8)),
  agreement_logic = mean(logic8[w$o8_native] == logic8[as.character(w$oesch8)]),
  agreement_row = mean(row_of[w$o8_native] == row_of[as.character(w$oesch8)]),
  table = table(harmonised_isco88 = droplevels(w$oesch8), native_isco08 = w$o8_native))

# Trajectory cell sizes
for (v in c("traj_v2", "prof_v2", "prof_v2A", "prof_vocc", "traj_v3", "prof_v3", "prof_v3A", "prof_v3occ", "prof_c3", "prof_c3A", "prof_c3occ", "lm_pattern",
            "traj_h_detail", "traj_h", "prof_h", "traj_vh", "prof_vh"))
  oesch_diag[[paste0("n_", v)]] <- cnt(v)

# First by last class with an occupation (respondents with 2+ waves with an occupation)
oesch_diag$first_last_8x8 <- xt(table(factor(oesch_traj$first_oesch8, levels = lv8),
                                      factor(oesch_traj$last_oesch8, levels = lv8)))

# -----------------------------------------------------------------------------
# 7. Cell sizes with all ELSOC data (all respondents, waves 1, 3, 5, 7)
# -----------------------------------------------------------------------------

occ <- oesch_long %>% filter(!is.na(logic)) %>% arrange(id, ola) %>%
  mutate(row = factor(vert2, 2:3, c("Lower row", "Upper row")),
         lvl3 = factor(vert3, 2:4, c("Low level", "Middle level", "High level")))
# person-waves (and distinct persons) in each vertical x horizontal cell
oesch_diag$all_pw_v2_logic <- xt(table(occ$row, occ$logic))
oesch_diag$all_pw_v3_logic <- xt(table(occ$lvl3, occ$logic))
oesch_diag$all_persons_v2_logic <- xt(with(distinct(occ, id, row, logic), table(row, logic)))
# transitions between consecutive waves with an occupation
tr <- occ %>% group_by(id) %>%
  mutate(row_to = lead(vert2), logic_to = lead(logic), oesch8_to = lead(oesch8)) %>%
  ungroup() %>% filter(!is.na(logic_to)) %>%
  mutate(vertical = factor(case_when(row_to > vert2 ~ "Up a row", row_to < vert2 ~ "Down a row", TRUE ~ "Same row"),
                           levels = c("Same row", "Up a row", "Down a row")),
         horizontal = factor(ifelse(logic_to == logic, "Same logic", "Other logic"), levels = c("Same logic", "Other logic")))
oesch_diag$all_tr_n <- c(transitions = nrow(tr), persons = n_distinct(tr$id))
oesch_diag$all_tr_v_h <- xt(table(tr$vertical, tr$horizontal))
oesch_diag$all_tr_logic_v <- xt(with(filter(tr, horizontal == "Same logic"), table(logic, vertical)))
oesch_diag$all_tr_logic_logic <- xt(table(tr$logic, tr$logic_to))
oesch_diag$all_tr_8x8 <- xt(table(droplevels(tr$oesch8), droplevels(tr$oesch8_to)))
# person-level trajectories
oesch_diag$all_traj_v2_h   <- xt(table(oesch_traj$prof_v2, oesch_traj$prof_h))
oesch_diag$all_traj_v3_h   <- xt(table(oesch_traj$prof_v3, oesch_traj$prof_h))
oesch_diag$all_traj_vocc_h <- xt(table(oesch_traj$prof_vocc, oesch_traj$prof_h))
oesch_diag$all_traj_vocc_htype <- xt(table(oesch_traj$prof_vocc, oesch_traj$traj_h))

save(oesch_long, oesch_traj, oesch_diag, file = here::here("other analysis/input/data/proc/elsoc_oesch.RData"))
cat("Saved other analysis/input/data/proc/elsoc_oesch.RData\n")
