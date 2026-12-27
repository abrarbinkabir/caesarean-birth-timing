##==============================================================================
## 02_main.R
## Cleaning MICS birth records, building calendar variables and estimating the models
##==============================================================================


##-------------------- Women's file, last birth in the past two years --------------------

for (y in c(2019, 2025)) {
  wm <- read_sav(file.path(input, y, "wm.sav"))

  ## dropping duplicate women
  print(sum(duplicated(wm[, c("WM1", "WM2", "LN")])))
  wm <- wm %>% distinct(WM1, WM2, LN, .keep_all = TRUE)

  ## keeping completed interviews with a live birth in the last two years
  wm <- wm %>% filter(WM17 == 1 & CM17 == 1)

  ## decoding the district name before value labels are dropped
  wm <- wm %>% mutate(district_name = as.character(as_factor(HH7A)))

  wm <- wm %>%
    select(WM1, WM2, LN, PSU, HH6, HH7A, district_name, wmweight, windex5, welevel, WB4,
           BH4D_last, BH4M_last, BH4Y_last, WM6D, WM6M, WM6Y,
           MN20, MN21, MN22, MN23, MN36, MN37U, MN37N, MN38) %>%
    zap_labels() %>%
    mutate(round = y)
  saveRDS(wm, file.path(data, paste0("wm_births_", y, ".rds")))
}

births <- bind_rows(readRDS(file.path(data, "wm_births_2019.rds")),
                    readRDS(file.path(data, "wm_births_2025.rds")))
stopifnot(!any(duplicated(births[, c("round", "WM1", "WM2", "LN")])))


##-------------------- Delivery type, place of birth and newborn care --------------------

## recoding survey missing codes
births <- births %>%
  mutate(across(c(MN21, MN22, MN36, MN38), ~ if_else(.x %in% 9, NA_real_, .x)),
         MN23      = if_else(MN23 %in% c(8, 9), NA_real_, MN23),
         MN20      = if_else(MN20 %in% 99, NA_real_, MN20),
         BH4D_last = if_else(BH4D_last %in% c(98, 99), NA_real_, BH4D_last))

## grouping the place of birth, code 34 is an NGO clinic in 2019 only
births <- births %>%
  mutate(birth_sector = case_when(MN20 %in% c(11, 12)                                    ~ 1,
                                  MN20 %in% 21:26                                        ~ 2,
                                  MN20 %in% c(31, 32, 33, 36) | (MN20 %in% 34 & round == 2025) ~ 3,
                                  MN20 %in% 41:46 | (MN20 %in% 34 & round == 2019)       ~ 4,
                                  MN20 %in% c(76, 96)                                    ~ 5))
sector_labels <- c("1" = "Home", "2" = "Public facility", "3" = "Private facility",
                   "4" = "NGO facility", "5" = "Other")
print(table(births$MN20, births$birth_sector, useNA = "ifany"))

## building the delivery type, home births are never caesarean
births <- births %>%
  mutate(facility_birth = as.integer(birth_sector %in% c(2, 3, 4)),
         caesarean      = if_else((facility_birth == 1 & !is.na(MN21)) | birth_sector %in% 1,
                                  as.integer(MN21 %in% 1), NA_integer_),
         planned_cs     = if_else(!is.na(caesarean), as.integer(caesarean %in% 1 & MN22 %in% 1), NA_integer_),
         emergency_cs   = if_else(!is.na(caesarean), as.integer(caesarean %in% 1 & MN22 %in% 2), NA_integer_),
         delivery_type  = case_when(emergency_cs %in% 1                    ~ 4,
                                    planned_cs %in% 1                      ~ 3,
                                    facility_birth == 1 & caesarean %in% 0 ~ 2,
                                    birth_sector %in% 1                    ~ 1))
type_labels <- c("1" = "Home birth", "2" = "Facility vaginal", "3" = "Planned caesarean",
                 "4" = "Emergency caesarean")

## building newborn care outcomes
births <- births %>%
  mutate(early_breastfeed = if_else(!is.na(MN37U) & MN37U != 9,
                                    as.integer(MN37U %in% 0 | (MN37U %in% 1 & MN37N %in% 0)), NA_integer_),
         early_breastfeed = if_else(MN36 %in% 2, 0L, early_breastfeed),
         skin_to_skin     = if_else(!is.na(MN23), as.integer(MN23 == 1), NA_integer_),
         prelacteal       = if_else(!is.na(MN38), as.integer(MN38 == 1), NA_integer_))

## harmonising mother's education, 2025 splits secondary and higher levels
births <- births %>%
  mutate(mother_edu = case_when(round == 2019 & welevel %in% 0:3     ~ welevel,
                                round == 2025 & welevel %in% c(0, 1) ~ welevel,
                                round == 2025 & welevel %in% c(2, 3) ~ 2,
                                round == 2025 & welevel %in% c(4, 5) ~ 3,
                                TRUE                                 ~ 9))

## building controls and dropping impossible ages
births <- births %>%
  mutate(mother_age      = if_else(between(WB4, 15, 49), WB4, NA_real_),
         wealth_quintile = windex5,
         poorest_40      = as.integer(windex5 %in% c(1, 2)),
         rural           = as.integer(HH6 %in% 2),
         cluster_id      = paste(round, PSU))

## cleaning the district name for mixed case, city corporations and spaces
births <- births %>%
  mutate(district_name = str_to_title(str_squish(district_name)),
         district_name = str_remove(district_name, " City Corporation"),
         district_id   = as.integer(factor(district_name)))


##-------------------- Calendar variables --------------------

## building the exact birth date and dropping impossible dates
births <- births %>%
  mutate(birth_date = as.Date(paste(BH4Y_last, BH4M_last, BH4D_last, sep = "-"), format = "%Y-%m-%d"))
print(sum(is.na(births$birth_date)))
births <- births %>% filter(!is.na(birth_date))

## flagging births dated the 1st or 15th
births <- births %>%
  mutate(birth_day   = as.integer(format(birth_date, "%d")),
         day_1_or_15 = as.integer(birth_day %in% c(1, 15)))
print(prop.table(table(births$day_1_or_15, births$round), 2))

## building the weekday, Friday is the weekly holiday and Saturday the second day off
births <- births %>%
  mutate(weekday  = as.integer(format(birth_date, "%w")),
         friday   = as.integer(weekday == 5),
         saturday = as.integer(weekday == 6))

## listing Eid-ul-Fitr and Eid-ul-Adha dates in Bangladesh for the birth years
eid_dates <- as.Date(c("2017-06-26", "2017-09-02", "2018-06-16", "2018-08-22", "2019-06-05", "2019-08-12",
                       "2023-04-22", "2023-06-29", "2024-04-11", "2024-06-17", "2025-03-31", "2025-06-07"))
births$days_to_eid <- NA_real_
for (d in seq_along(eid_dates)) {
  gap    <- as.numeric(births$birth_date - eid_dates[d])
  closer <- is.na(births$days_to_eid) | abs(gap) < abs(births$days_to_eid)
  births$days_to_eid[closer] <- gap[closer]
}
births <- births %>% mutate(eid_window = as.integer(abs(days_to_eid) <= 2))

## building month-by-year fixed effects
births <- births %>% mutate(month_year = format(birth_date, "%Y-%m"))

print(colSums(is.na(births[, c("caesarean", "planned_cs", "early_breastfeed", "skin_to_skin",
                               "prelacteal", "mother_age")])))
saveRDS(births, file.path(data, "births_sample.rds"))


##-------------------- Daily birth counts --------------------

## counting births by day and delivery type
births_daily <- births %>%
  mutate(n_home            = as.integer(delivery_type %in% 1),
         n_vaginal         = as.integer(delivery_type %in% 2),
         n_planned         = as.integer(delivery_type %in% 3),
         n_emergency       = as.integer(delivery_type %in% 4),
         n_planned_private = as.integer(delivery_type %in% 3 & birth_sector %in% 3),
         n_planned_public  = as.integer(delivery_type %in% 3 & birth_sector %in% 2)) %>%
  group_by(round, birth_date) %>%
  summarise(across(starts_with("n_"), sum), .groups = "drop")

## filling days with no births as zeros
births_daily <- births_daily %>%
  group_by(round) %>%
  complete(birth_date = seq(min(birth_date), max(birth_date), by = "day")) %>%
  ungroup() %>%
  mutate(across(starts_with("n_"), ~ replace_na(.x, 0L)))

## rebuilding the calendar variables on the full set of days
births_daily <- births_daily %>%
  mutate(weekday    = as.integer(format(birth_date, "%w")),
         month_year = format(birth_date, "%Y-%m"))
births_daily$days_to_eid <- NA_real_
for (d in seq_along(eid_dates)) {
  gap    <- as.numeric(births_daily$birth_date - eid_dates[d])
  closer <- is.na(births_daily$days_to_eid) | abs(gap) < abs(births_daily$days_to_eid)
  births_daily$days_to_eid[closer] <- gap[closer]
}
births_daily <- births_daily %>% mutate(eid_window = as.integer(abs(days_to_eid) <= 2))
saveRDS(births_daily, file.path(data, "births_daily.rds"))


##-------------------- Timing and newborn care estimates --------------------

births <- readRDS(file.path(data, "births_sample.rds"))

## setting the timing variables, instruments, controls, weights and fixed effects
weight <- ~wmweight
setFixest_fml(..timing      = ~ friday + saturday + eid_window,
              ..instruments = ~ friday + eid_window,
              ..controls    = ~ mother_age,
              ..birth_fe    = ~ month_year + district_id + wealth_quintile + mother_edu)

est <- list()

## Table 2. caesarean on Fridays and around Eid in all, private and public facilities
est$cs_all     <- feols(caesarean  ~ ..timing + ..controls | ..birth_fe, data = births, subset = ~ facility_birth == 1,
                        weights = weight, cluster = ~cluster_id)
est$pl_all     <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births, subset = ~ facility_birth == 1,
                        weights = weight, cluster = ~cluster_id)
est$cs_private <- feols(caesarean  ~ ..timing + ..controls | ..birth_fe, data = births, subset = ~ birth_sector == 3,
                        weights = weight, cluster = ~cluster_id)
est$pl_private <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births, subset = ~ birth_sector == 3,
                        weights = weight, cluster = ~cluster_id)
est$cs_public  <- feols(caesarean  ~ ..timing + ..controls | ..birth_fe, data = births, subset = ~ birth_sector == 2,
                        weights = weight, cluster = ~cluster_id)
est$pl_public  <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births, subset = ~ birth_sector == 2,
                        weights = weight, cluster = ~cluster_id)

## Table 7. caesarean delivery and newborn care, OLS and 2SLS with holiday instruments
for (y in c("early_breastfeed", "skin_to_skin", "prelacteal")) {
  est[[paste0("ols_", y)]] <- feols(as.formula(paste(y, "~ caesarean + ..controls | ..birth_fe")),
                                    data = births, subset = ~ facility_birth == 1,
                                    weights = weight, cluster = ~cluster_id)
  iv <- feols(as.formula(paste(y, "~ ..controls | ..birth_fe | caesarean ~ ..instruments")),
              data = births, subset = ~ facility_birth == 1, weights = weight, cluster = ~cluster_id)
  iv$kp_f <- fitstat(iv, "ivwald1")[[1]]$stat
  est[[paste0("iv_", y)]] <- iv
}

## adding the outcome mean and saving each model
for (m in names(est)) {
  print(summary(est[[m]]))
  est[[m]]$ymean <- weighted.mean(model.matrix(est[[m]], type = "lhs"), births$wmweight[obs(est[[m]])])
  saveRDS(est[[m]], file.path(data, paste0("est_", m, ".rds")))
}

## Table 3. daily birth counts by weekday and around Eid with Poisson models
births_daily <- readRDS(file.path(data, "births_daily.rds"))
for (v in c("n_planned", "n_emergency", "n_vaginal", "n_home", "n_planned_private", "n_planned_public")) {
  pois <- fepois(as.formula(paste(v, "~ i(weekday, ref = 1) + eid_window | month_year")),
                 data = births_daily, vcov = "hetero")
  print(summary(pois))
  saveRDS(pois, file.path(data, paste0("est_pois_", v, ".rds")))
}


##-------------------- Robustness estimates --------------------

births <- readRDS(file.path(data, "births_sample.rds"))
est <- list()

## Table 4. dropping births dated the 1st or 15th
est$nh_cs <- feols(caesarean ~ ..timing + ..controls | ..birth_fe, data = births,
                   subset = ~ facility_birth == 1 & day_1_or_15 == 0, weights = weight, cluster = ~cluster_id)
est$nh_pl <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births,
                   subset = ~ facility_birth == 1 & day_1_or_15 == 0, weights = weight, cluster = ~cluster_id)
est$nh_pl_private <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births,
                           subset = ~ birth_sector == 3 & day_1_or_15 == 0, weights = weight, cluster = ~cluster_id)

## Table 5. caesarean timing in each round
for (y in c(2019, 2025)) {
  est[[paste0("r_pl_", y)]] <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births,
                                     subset = births$facility_birth == 1 & births$round == y,
                                     weights = weight, cluster = ~cluster_id)
  est[[paste0("r_pr_", y)]] <- feols(planned_cs ~ ..timing + ..controls | ..birth_fe, data = births,
                                     subset = births$birth_sector %in% 3 & births$round == y,
                                     weights = weight, cluster = ~cluster_id)
}

## Table 8. reduced form in facilities and placebo among home births where no caesarean happens
for (y in c("early_breastfeed", "skin_to_skin", "prelacteal")) {
  est[[paste0("fac_", y)]]  <- feols(as.formula(paste(y, "~ ..instruments + ..controls | ..birth_fe")),
                                     data = births, subset = ~ facility_birth == 1,
                                     weights = weight, cluster = ~cluster_id)
  est[[paste0("home_", y)]] <- feols(as.formula(paste(y, "~ ..instruments + ..controls | ..birth_fe")),
                                     data = births, subset = ~ birth_sector == 1,
                                     weights = weight, cluster = ~cluster_id)
}

## Table 6. first stage by household wealth and area
groups <- list(births$poorest_40 == 1, births$poorest_40 == 0, births$rural == 1, births$rural == 0)
for (i in 1:4) {
  est[[paste0("fs_", i)]] <- feols(caesarean ~ ..instruments + ..controls | ..birth_fe, data = births,
                                   subset = births$facility_birth == 1 & groups[[i]],
                                   weights = weight, cluster = ~cluster_id)
}

## adding the outcome mean and saving each model
for (m in names(est)) {
  print(summary(est[[m]]))
  est[[m]]$ymean <- weighted.mean(model.matrix(est[[m]], type = "lhs"), births$wmweight[obs(est[[m]])])
  saveRDS(est[[m]], file.path(data, paste0("est_", m, ".rds")))
}
