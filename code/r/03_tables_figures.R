##==============================================================================
## 03_tables_figures.R
## Building the tables and figures of the paper from the saved estimates
##==============================================================================


##-------------------- Saved estimates --------------------

## loading every saved model under its own name
est <- list()
for (f in list.files(data, pattern = "^est_.*\\.rds$")) {
  name <- sub("\\.rds$", "", sub("^est_", "", f))
  est[[name]] <- readRDS(file.path(data, f))
}


##-------------------- Tables --------------------

table_dict <- c("friday" = "Born on a Friday", "saturday" = "Born on a Saturday",
                "eid_window" = "Born within 2 days of Eid", "caesarean" = "Caesarean delivery",
                "month_year" = "Month X year", "district_id" = "District",
                "wealth_quintile" = "Wealth quintile", "mother_edu" = "Mother's education",
                "cluster_id" = "PSU")

births <- readRDS(file.path(data, "births_sample.rds"))

## Table 1. births by place and delivery type in each round
tab1 <- data.frame()
for (y in c(2019, 2025)) {
  in_round <- births %>% filter(round == y, !is.na(birth_sector), !is.na(delivery_type))
  shares <- 100 * prop.table(table(factor(in_round$birth_sector, levels = 1:5, labels = sector_labels),
                                   factor(in_round$delivery_type, levels = 1:4, labels = type_labels)), 1)
  shares <- as.data.frame.matrix(round(shares, 1))
  names(shares) <- paste(y, names(shares))
  if (y == 2019) tab1 <- shares else tab1 <- cbind(tab1, shares)
}
writeLines(kable(tab1, format = "latex", booktabs = TRUE),
           file.path(tables, "tab1_births_by_place_type_r.tex"))

## Table 2. caesarean on Fridays and around Eid in facility births
models <- list(est$cs_all, est$pl_all, est$cs_private, est$pl_private, est$cs_public, est$pl_public)
etable(models, keep = c("%friday", "%saturday", "%eid_window"), dict = table_dict, digits = "r3",
       depvar = FALSE, fitstat = ~n,
       headers = list("Sample:" = list("All facilities" = 2, "Private" = 2, "Public" = 2)),
       extralines = list("Outcome" = c("Any CS", "Planned", "Any CS", "Planned", "Any CS", "Planned"),
                         "Outcome mean" = sprintf("%.3f", sapply(models, function(m) m$ymean))),
       tex = TRUE, file = file.path(tables, "tab2_cs_friday_eid_r.tex"), replace = TRUE)

## Table 3. daily birth counts by weekday and around Eid
pois_names <- c("pois_n_planned", "pois_n_emergency", "pois_n_vaginal", "pois_n_home",
                "pois_n_planned_private", "pois_n_planned_public")
pois_rows  <- c("weekday::0" = "Sunday", "weekday::2" = "Tuesday", "weekday::3" = "Wednesday",
                "weekday::4" = "Thursday", "weekday::5" = "Friday", "weekday::6" = "Saturday",
                "eid_window" = "Within 2 days of Eid")
tab3 <- data.frame(term = c(rbind(pois_rows, "")), stringsAsFactors = FALSE)
for (m in pois_names) {
  b   <- coef(est[[m]])[names(pois_rows)]
  se  <- se(est[[m]])[names(pois_rows)]
  p   <- pvalue(est[[m]])[names(pois_rows)]
  sig <- ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))
  tab3[[m]] <- c(rbind(sprintf("%.3f%s", exp(b), sig), sprintf("(%.3f)", exp(b) * se)))
}
tab3 <- rbind(tab3, c("Days", sapply(pois_names, function(m) format(nobs(est[[m]]), big.mark = ","))))
names(tab3) <- c("", "Planned CS", "Emergency CS", "Vaginal", "Home", "Planned, private", "Planned, public")
writeLines(kable(tab3, format = "latex", booktabs = TRUE, row.names = FALSE),
           file.path(tables, "tab3_daily_counts_poisson_r.tex"))

## Table 4. dropping births dated the 1st or 15th
models <- list(est$nh_cs, est$nh_pl, est$nh_pl_private)
etable(models, keep = c("%friday", "%saturday", "%eid_window"), dict = table_dict, digits = "r3",
       depvar = FALSE, fitstat = ~n, headers = c("Any CS", "Planned", "Planned, private"),
       extralines = list("Outcome mean" = sprintf("%.3f", sapply(models, function(m) m$ymean))),
       tex = TRUE, file = file.path(tables, "tab4_no_day_1_or_15_r.tex"), replace = TRUE)

## Table 5. caesarean timing in each round
models <- list(est$r_pl_2019, est$r_pr_2019, est$r_pl_2025, est$r_pr_2025)
etable(models, keep = c("%friday", "%saturday", "%eid_window"), dict = table_dict, digits = "r3",
       depvar = FALSE, fitstat = ~n, headers = list("Round:" = list("2019" = 2, "2025" = 2)),
       extralines = list("Sample" = c("All facilities", "Private", "All facilities", "Private"),
                         "Outcome mean" = sprintf("%.3f", sapply(models, function(m) m$ymean))),
       tex = TRUE, file = file.path(tables, "tab5_by_round_r.tex"), replace = TRUE)

## Table 6. first stage by household wealth and area
models <- list(est$fs_1, est$fs_2, est$fs_3, est$fs_4)
etable(models, keep = c("%friday", "%eid_window"), dict = table_dict, digits = "r3",
       depvar = FALSE, fitstat = ~n, headers = c("Poorest 40%", "Richer 60%", "Rural", "Urban"),
       extralines = list("Outcome mean" = sprintf("%.3f", sapply(models, function(m) m$ymean))),
       tex = TRUE, file = file.path(tables, "tab6_first_stage_groups_r.tex"), replace = TRUE)

## Table 7. caesarean delivery and newborn care
models <- list(est$ols_early_breastfeed, est$iv_early_breastfeed, est$ols_skin_to_skin, est$iv_skin_to_skin,
               est$ols_prelacteal, est$iv_prelacteal)
etable(models, keep = c("%caesarean", "%fit_caesarean"), dict = c(table_dict, "fit_caesarean" = "Caesarean delivery"),
       digits = "r3", depvar = FALSE, fitstat = ~n, stage = 2,
       headers = list("Outcome:" = list("Breastfed within 1 hour" = 2, "Skin-to-skin" = 2, "Other liquids first" = 2)),
       extralines = list("Method" = c("OLS", "2SLS", "OLS", "2SLS", "OLS", "2SLS"),
                         "Outcome mean" = sprintf("%.3f", sapply(models, function(m) m$ymean)),
                         "Kleibergen-Paap F" = c("", sprintf("%.1f", est$iv_early_breastfeed$kp_f),
                                                 "", sprintf("%.1f", est$iv_skin_to_skin$kp_f),
                                                 "", sprintf("%.1f", est$iv_prelacteal$kp_f))),
       tex = TRUE, file = file.path(tables, "tab7_cs_newborn_care_iv_r.tex"), replace = TRUE)

## Table 8. reduced form in facilities and placebo among home births
models <- list(est$fac_early_breastfeed, est$home_early_breastfeed, est$fac_skin_to_skin, est$home_skin_to_skin,
               est$fac_prelacteal, est$home_prelacteal)
etable(models, keep = c("%friday", "%eid_window"), dict = table_dict, digits = "r3",
       depvar = FALSE, fitstat = ~n,
       headers = list("Outcome:" = list("Breastfed within 1 hour" = 2, "Skin-to-skin" = 2, "Other liquids first" = 2)),
       extralines = list("Sample" = c("Facility", "Home", "Facility", "Home", "Facility", "Home"),
                         "Outcome mean" = sprintf("%.3f", sapply(models, function(m) m$ymean))),
       tex = TRUE, file = file.path(tables, "tab8_reduced_form_home_placebo_r.tex"), replace = TRUE)


##-------------------- Figures --------------------

graph_style <- theme_classic(base_size = 13) +
  theme(panel.grid.major.y = element_line(colour = "grey88"),
        legend.position = "bottom", legend.title = element_blank(),
        axis.title.x = element_text(margin = margin(t = 10)),
        axis.title.y = element_text(margin = margin(r = 8)))
theme_set(graph_style)

week_labels <- c("Sat", "Sun", "Mon", "Tue", "Wed", "Thu", "Fri")
births <- births %>% mutate(plot_day = if_else(weekday == 6, 0, weekday + 1))

## Figure 1. caesarean rate by place of birth and round
cs_rate <- births %>%
  filter(facility_birth == 1, !is.na(caesarean)) %>%
  group_by(birth_sector, round) %>%
  summarise(caesarean = mean(caesarean), .groups = "drop") %>%
  mutate(sector = factor(sector_labels[as.character(birth_sector)], levels = sector_labels))
p <- ggplot(cs_rate, aes(x = sector, y = caesarean, fill = factor(round))) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("2019" = "grey65", "2025" = "navy")) +
  labs(x = NULL, y = "Share of births by caesarean")
ggsave(plot = p, filename = file.path(figures, "fig1_cs_rate_by_sector_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 2. births by calendar month and delivery type
monthly <- births %>%
  filter(delivery_type %in% c(2, 3)) %>%
  mutate(type = factor(type_labels[as.character(delivery_type)], levels = type_labels[c("2", "3")]))
p <- ggplot(monthly, aes(x = month_year, fill = type)) +
  geom_bar() +
  scale_fill_manual(values = c("Facility vaginal" = "grey65", "Planned caesarean" = "navy")) +
  labs(x = "Birth month, 2017-19 and 2023-25", y = "Births") +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
ggsave(plot = p, filename = file.path(figures, "fig2_births_by_month_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 3. reported day of the month and the heaping on round days
p <- ggplot(births, aes(x = birth_day)) +
  geom_bar(aes(y = after_stat(100 * count / sum(count))), fill = "navy", alpha = 0.7) +
  labs(x = "Day of the month of birth", y = "Percent of births")
ggsave(plot = p, filename = file.path(figures, "fig3_day_of_month_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 4. births by weekday relative to an even spread, by delivery type
by_type <- births %>%
  filter(!is.na(delivery_type)) %>%
  count(delivery_type, plot_day, name = "births") %>%
  group_by(delivery_type) %>%
  mutate(weekday_index = births / (sum(births) / 7),
         type = factor(type_labels[as.character(delivery_type)], levels = type_labels[c("3", "4", "2", "1")]))
p <- ggplot(by_type, aes(x = plot_day, y = weekday_index, colour = type, linetype = type)) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line() + geom_point(size = 2.5) +
  scale_colour_manual(values = c("navy", "maroon", "grey45", "grey70")) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "dashed")) +
  scale_x_continuous(breaks = 0:6, labels = week_labels) +
  labs(x = NULL, y = "Births relative to an even spread") +
  guides(colour = guide_legend(nrow = 2))
ggsave(plot = p, filename = file.path(figures, "fig4_weekday_by_type_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 5. caesarean share by weekday among facility births
cs_weekday <- births %>%
  filter(facility_birth == 1, !is.na(caesarean)) %>%
  group_by(plot_day) %>%
  summarise(cs_mean = mean(caesarean), cs_sd = sd(caesarean), cs_n = n()) %>%
  mutate(hi = cs_mean + 1.96 * cs_sd / sqrt(cs_n),
         lo = cs_mean - 1.96 * cs_sd / sqrt(cs_n))
p <- ggplot(cs_weekday, aes(x = plot_day, y = cs_mean)) +
  geom_col(fill = "navy", width = 0.7) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2) +
  coord_cartesian(ylim = c(0.6, NA)) +
  scale_x_continuous(breaks = 0:6, labels = week_labels) +
  labs(x = NULL, y = "Share of facility births by caesarean")
ggsave(plot = p, filename = file.path(figures, "fig5_cs_share_by_weekday_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 6. planned caesareans by weekday, private against public facilities
planned_sector <- births %>%
  filter(planned_cs == 1, birth_sector %in% c(2, 3)) %>%
  count(birth_sector, plot_day, name = "births") %>%
  group_by(birth_sector) %>%
  mutate(weekday_index = births / (sum(births) / 7),
         sector = factor(sector_labels[as.character(birth_sector)], levels = sector_labels[c("3", "2")]))
p <- ggplot(planned_sector, aes(x = plot_day, y = weekday_index, colour = sector)) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line() + geom_point(size = 2.5) +
  scale_colour_manual(values = c("Private facility" = "navy", "Public facility" = "maroon")) +
  scale_x_continuous(breaks = 0:6, labels = week_labels) +
  labs(x = NULL, y = "Planned caesareans relative to an even spread")
ggsave(plot = p, filename = file.path(figures, "fig6_planned_cs_private_public_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 7. emergency caesareans by weekday, private against public facilities
emergency_sector <- births %>%
  filter(emergency_cs == 1, birth_sector %in% c(2, 3)) %>%
  count(birth_sector, plot_day, name = "births") %>%
  group_by(birth_sector) %>%
  mutate(weekday_index = births / (sum(births) / 7),
         sector = factor(sector_labels[as.character(birth_sector)], levels = sector_labels[c("3", "2")]))
p <- ggplot(emergency_sector, aes(x = plot_day, y = weekday_index, colour = sector)) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line() + geom_point(size = 2.5) +
  scale_colour_manual(values = c("Private facility" = "navy", "Public facility" = "maroon")) +
  scale_x_continuous(breaks = 0:6, labels = week_labels) +
  labs(x = NULL, y = "Emergency caesareans relative to an even spread")
ggsave(plot = p, filename = file.path(figures, "fig7_emergency_cs_private_public_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 8. planned caesareans by weekday in each round
planned_round <- births %>%
  filter(planned_cs == 1) %>%
  count(round, plot_day, name = "births") %>%
  group_by(round) %>%
  mutate(weekday_index = births / (sum(births) / 7),
         period = if_else(round == 2019, "2017-19 births", "2023-25 births"))
p <- ggplot(planned_round, aes(x = plot_day, y = weekday_index, colour = period)) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line() + geom_point(size = 2.5) +
  scale_colour_manual(values = c("2017-19 births" = "grey50", "2023-25 births" = "navy")) +
  scale_x_continuous(breaks = 0:6, labels = week_labels) +
  labs(x = NULL, y = "Planned caesareans relative to an even spread")
ggsave(plot = p, filename = file.path(figures, "fig8_planned_cs_by_round_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)

## Figure 9. births around Eid, planned caesareans against vaginal births
around_eid <- readRDS(file.path(data, "births_daily.rds")) %>%
  filter(between(days_to_eid, -10, 10)) %>%
  group_by(days_to_eid) %>%
  summarise(n_planned = mean(n_planned), n_vaginal = mean(n_vaginal)) %>%
  mutate(n_planned_index = n_planned / mean(n_planned[abs(days_to_eid) > 3]),
         n_vaginal_index = n_vaginal / mean(n_vaginal[abs(days_to_eid) > 3])) %>%
  pivot_longer(c(n_planned_index, n_vaginal_index), names_to = "type", values_to = "index") %>%
  mutate(type = if_else(type == "n_planned_index", "Planned caesarean", "Facility vaginal"))
p <- ggplot(around_eid, aes(x = days_to_eid, y = index, colour = type)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line() + geom_point(size = 2.5) +
  scale_colour_manual(values = c("Planned caesarean" = "navy", "Facility vaginal" = "grey50")) +
  labs(x = "Days from Eid", y = "Births relative to days 4-10 away")
ggsave(plot = p, filename = file.path(figures, "fig9_births_around_eid_r.png"), width = 8, height = 5.5, dpi = 300, device = agg_png)
