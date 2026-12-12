
library(tidyverse)
library(haven)


gss <- read_dta("/Users/edwardblaha/DataWrangling/Final/GSS 1972-2024 Cumulative/gss7224_r1.dta",
                col_select = c(year, partyid, polviews, wtssps,
                               natfare, natfarey, natsoc, natrace,
                               racdif1, racdif2, racdif4, wrkwayup))

#2008-2024 
gss <- gss |>
  filter(year >= 2008) |>
  mutate(year = as.numeric(year),
         partyid = as.numeric(partyid),
         polviews = as.numeric(polviews),
         wtssps = as.numeric(wtssps),
         natfare = as.numeric(natfare),
         natfarey = as.numeric(natfarey),
         natsoc = as.numeric(natsoc),
         natrace = as.numeric(natrace))

#Leaners count with their party
gss <- gss |>
  mutate(party_recode = case_when(
    partyid %in% 0:2 ~ "Democrat",
    partyid %in% 4:6 ~ "Republican",
    partyid %in% c(3, 7) ~ NA
  ))

#Racial resentment index
#racdif1- differences not mainly due to discrimination
#racdif2- differences are due to in-born learning ability
#racdif4- differences are due to lack of will
#wrkwayup- agree Black people should overcome prejudice without special favors

gss <- gss |>
  mutate(racdif1_recode = case_when(
    racdif1 == 2 ~ 1,
    racdif1 == 1 ~ 0
  ),
  racdif2_recode = case_when(
    racdif2 == 1 ~ 1,
    racdif2 == 2 ~ 0
  ),
  racdif4_recode = case_when(
    racdif4 == 1 ~ 1,
    racdif4 == 2 ~ 0
  ),
  wrkwayup_recode = case_when(
    wrkwayup %in% 1:2 ~ 1,
    wrkwayup %in% 3:5 ~ 0
  ))

gss <- gss |>
  mutate(resent_index = racdif1_recode + racdif2_recode + racdif4_recode + wrkwayup_recode)

#natfare and natfarey go to random halves of the sample

gss_long <- gss |>
  select(year, party_recode, polviews, wtssps, resent_index, natfare, natfarey, natsoc, natrace) |>
  pivot_longer(c(natfare, natfarey, natsoc, natrace),
               names_to = "item",
               values_to = "spending") |>
  filter(!is.na(spending))

gss_long <- gss_long |>
  mutate(program = case_when(
    item == "natfare" ~ "Welfare",
    item == "natfarey" ~ "Assistance to the poor",
    item == "natrace" ~ "Improving conditions\nof Black people",
    item == "natsoc" ~ "Social Security"
  ),
  too_much = if_else(spending == 3, 1, 0))

party_colors <- c("Democrat" = "#2E74C0",
                  "Republican" = "#CB454A")

#Graph 1: Partisan gap on each program
PartyShares <- gss_long |>
  filter(!is.na(party_recode)) |>
  group_by(program, party_recode) |>
  summarise(share = weighted.mean(too_much, wtssps) * 100,
            .groups = "drop")

PartyGaps <- PartyShares |>
  pivot_wider(names_from = party_recode, values_from = share) |>
  mutate(gap = Republican - Democrat) |>
  arrange(gap)
PartyGaps

#Sort programs by the size of the gap (biggest at top)
PartyShares <- PartyShares |>
  mutate(program = factor(program, levels = PartyGaps$program))
PartyGaps <- PartyGaps |>
  mutate(program = factor(program, levels = PartyGaps$program))

PartyGapPlot <- ggplot(PartyShares, aes(x = share, y = program)) +
  geom_segment(data = PartyGaps, aes(x = Democrat, xend = Republican, y = program, yend = program),
               color = "gray80", linewidth = 2.5) +
  geom_point(aes(color = party_recode), size = 6) +
  geom_text(data = PartyGaps, aes(x = Republican, y = program, label = paste0("+", round(gap), " pts")),
            hjust = -0.4, size = 5) +
  scale_color_manual(values = party_colors) +
  scale_x_continuous(limits = c(0, 80), breaks = seq(0, 80, by = 20), labels = function(x) paste0(x, "%")) +
  labs(title = "Republicans and Democrats Split Most on Welfare",
       subtitle = "Share saying the U.S. spends \"too much\" on each, 2008-2024",
       x = NULL, y = NULL, color = NULL,
       caption = "Leaners counted with their party. \nSource: General Social Survey 1972-2024") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 22),
        plot.subtitle = element_text(hjust = 0.5),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "top")
PartyGapPlot
ggsave("Graph1_PartisanGap.png", PartyGapPlot, width = 11, height = 6.5)

#The parties are 5 points apart on Social Security, 14 on assistance to the poor, 19 on Black people, and 34 on welfare

#Graph 2: Republicans, least vs. most racially resentful
#Low = 0-1 resentful answers, High = 3-4
resent_colors <- c("Least resentful (0-1 of 4)" = "#F0A3A4",
                   "Most resentful (3-4 of 4)" = "#9E1B1F")

RepResent <- gss_long |>
  filter(party_recode == "Republican" & !is.na(resent_index)) |>
  mutate(resent_group = case_when(
    resent_index %in% 0:1 ~ "Least resentful (0-1 of 4)",
    resent_index == 2 ~ NA,
    resent_index %in% 3:4 ~ "Most resentful (3-4 of 4)"
  )) |>
  filter(!is.na(resent_group))

RepResentShares <- RepResent |>
  group_by(program, resent_group) |>
  summarise(share = weighted.mean(too_much, wtssps) * 100,
            n = n(),
            .groups = "drop")
RepResentShares

RepResentGaps <- RepResentShares |>
  select(program, resent_group, share) |>
  pivot_wider(names_from = resent_group, values_from = share) |>
  rename(low = `Least resentful (0-1 of 4)`,
         high = `Most resentful (3-4 of 4)`) |>
  mutate(gap = high - low) |>
  arrange(gap)
RepResentGaps

RepResentShares <- RepResentShares |>
  mutate(program = factor(program, levels = RepResentGaps$program))
RepResentGaps <- RepResentGaps |>
  mutate(program = factor(program, levels = RepResentGaps$program))

ResentGapPlot <- ggplot(RepResentShares, aes(x = share, y = program)) +
  geom_segment(data = RepResentGaps, aes(x = low, xend = high, y = program, yend = program),
               color = "gray80", linewidth = 2.5) +
  geom_point(aes(color = resent_group), size = 6) +
  geom_text(data = RepResentGaps, aes(x = pmax(low, high), y = program,
                                      label = if_else(gap >= 0, paste0("+", round(gap), " pts"), paste0(round(gap), " pts"))),
            hjust = -0.4, size = 5) +
  scale_color_manual(values = resent_colors) +
  scale_x_continuous(limits = c(0, 80), breaks = seq(0, 80, by = 20), labels = function(x) paste0(x, "%")) +
  labs(title = "Among Republicans, Racial Resentment Tracks\nOpposition to Welfare, Not Social Security",
       subtitle = "Share of Republicans saying the U.S. spends \"too much\" on each, 2008-2024",
       x = NULL, y = NULL, color = NULL,
       caption = "Resentment index: number of racially resentful answers to 4 questions. \n Source: General Social Survey 1972-2024") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 22),
        plot.subtitle = element_text(hjust = 0.5),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "top")
ResentGapPlot
ggsave("Graph2_ResentmentRepublicans.png", ResentGapPlot, width = 11, height = 6.5)

#Most vs. least resentful Republicans: +28 pts on Black people, +26 on welfare, +12 on the poor, 0 on Social Security

#Graph 2b: Democrats, least vs. most racially resentful
dem_resent_colors <- c("Least resentful (0-1 of 4)" = "#9DC3E6",
                       "Most resentful (3-4 of 4)" = "#1F4E8C")

DemResent <- gss_long |>
  filter(party_recode == "Democrat" & !is.na(resent_index)) |>
  mutate(resent_group = case_when(
    resent_index %in% 0:1 ~ "Least resentful (0-1 of 4)",
    resent_index == 2 ~ NA,
    resent_index %in% 3:4 ~ "Most resentful (3-4 of 4)"
  )) |>
  filter(!is.na(resent_group))

DemResentShares <- DemResent |>
  group_by(program, resent_group) |>
  summarise(share = weighted.mean(too_much, wtssps) * 100,
            n = n(),
            .groups = "drop")
DemResentShares

DemResentGaps <- DemResentShares |>
  select(program, resent_group, share) |>
  pivot_wider(names_from = resent_group, values_from = share) |>
  rename(low = `Least resentful (0-1 of 4)`,
         high = `Most resentful (3-4 of 4)`) |>
  mutate(gap = high - low) |>
  arrange(gap)
DemResentGaps

DemResentShares <- DemResentShares |>
  mutate(program = factor(program, levels = DemResentGaps$program))
DemResentGaps <- DemResentGaps |>
  mutate(program = factor(program, levels = DemResentGaps$program))

DemResentGapPlot <- ggplot(DemResentShares, aes(x = share, y = program)) +
  geom_segment(data = DemResentGaps, aes(x = low, xend = high, y = program, yend = program),
               color = "gray80", linewidth = 2.5) +
  geom_point(aes(color = resent_group), size = 6) +
  geom_text(data = DemResentGaps, aes(x = pmax(low, high), y = program,
                                      label = if_else(gap >= 0, paste0("+", round(gap), " pts"), paste0(round(gap), " pts"))),
            hjust = -0.4, size = 5) +
  scale_color_manual(values = dem_resent_colors) +
  scale_x_continuous(limits = c(0, 80), breaks = seq(0, 80, by = 20), labels = function(x) paste0(x, "%")) +
  labs(title = "Among Democrats, Racial Resentment Also Tracks\nOpposition to Welfare, Not Social Security",
       subtitle = "Share of Democrats saying the U.S. spends \"too much\" on each, 2008-2024",
       x = NULL, y = NULL, color = NULL,
       caption = "Resentment index: number of racially resentful answers to 4 questions. \n Source: General Social Survey 1972-2024") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 22),
        plot.subtitle = element_text(hjust = 0.5),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "top")
DemResentGapPlot
ggsave("Graph2b_ResentmentDemocrats.png", DemResentGapPlot, width = 11, height = 6.5)

#Most vs. least resentful Democrats: +27 pts on welfare, +15 on Black people, +6 on the poor, 0 on Social Security
#Same pattern as Republicans, but Democrats start lower on everything

#Graph 3: The "welfare" label effect, by resentment score (Republicans only)
#Same programs, different word: how many more say "too much" when it's called welfare?
#Shows both wordings side by side, with the gap between them written above each pair
LabelShares <- gss_long |>
  filter(party_recode == "Republican" & !is.na(resent_index)) |>
  filter(item %in% c("natfare", "natfarey")) |>
  group_by(resent_index, item) |>
  summarise(share = weighted.mean(too_much, wtssps) * 100,
            n = n(),
            .groups = "drop")
LabelShares

LabelShares <- LabelShares |>
  mutate(wording = case_when(
    item == "natfare" ~ "Asked about \"welfare\"",
    item == "natfarey" ~ "Asked about \"assistance to the poor\""
  ))

LabelEffect <- LabelShares |>
  select(resent_index, item, share) |>
  pivot_wider(names_from = item, values_from = share) |>
  mutate(label_gap = natfare - natfarey)
LabelEffect

rep_wording_colors <- c("Asked about \"welfare\"" = "#9E1B1F",
                        "Asked about \"assistance to the poor\"" = "#F0A3A4")

LabelPlot <- ggplot(LabelShares, aes(x = factor(resent_index), y = share, fill = wording)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = round(share)), position = position_dodge(width = 0.8), vjust = -0.5, size = 5) +
  geom_text(data = LabelEffect, aes(x = factor(resent_index), y = natfare + 14,
                                    label = paste0("Gap: +", round(label_gap))),
            inherit.aes = FALSE, size = 5, fontface = "bold", color = "gray30") +
  scale_fill_manual(values = rep_wording_colors) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20), labels = function(x) paste0(x, "%")) +
  labs(title = "Republicans: \"Welfare\" vs. \"Assistance to the Poor\"",
       subtitle = "Percent saying the U.S. spends too much, by number of racially resentful answers",
       x = "Number of racially resentful answers (0-4)", y = "Percent saying \"too much\"", fill = NULL,
       caption = "Each person was randomly asked one of the two wordings. Source: General Social Survey 2008-2024") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 13),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "top")
LabelPlot
ggsave("Graph3_WelfareLabel.png", LabelPlot, width = 11, height = 6.5)

#The "welfare" penalty grows from 22 points (0 resentful answers) to 60 points (4 of 4)
#Score of 4 is the smallest group (69 asked "welfare", 96 asked "the poor")

#Graph 3b: The "welfare" label effect, by resentment score (Democrats only)
DemLabelShares <- gss_long |>
  filter(party_recode == "Democrat" & !is.na(resent_index)) |>
  filter(item %in% c("natfare", "natfarey")) |>
  group_by(resent_index, item) |>
  summarise(share = weighted.mean(too_much, wtssps) * 100,
            n = n(),
            .groups = "drop")
DemLabelShares

DemLabelShares <- DemLabelShares |>
  mutate(wording = case_when(
    item == "natfare" ~ "Asked about \"welfare\"",
    item == "natfarey" ~ "Asked about \"assistance to the poor\""
  ))

DemLabelEffect <- DemLabelShares |>
  select(resent_index, item, share) |>
  pivot_wider(names_from = item, values_from = share) |>
  mutate(label_gap = natfare - natfarey)
DemLabelEffect

dem_wording_colors <- c("Asked about \"welfare\"" = "#1F4E8C",
                        "Asked about \"assistance to the poor\"" = "#9DC3E6")

DemLabelPlot <- ggplot(DemLabelShares, aes(x = factor(resent_index), y = share, fill = wording)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = round(share)), position = position_dodge(width = 0.8), vjust = -0.5, size = 5) +
  geom_text(data = DemLabelEffect, aes(x = factor(resent_index), y = natfare + 14,
                                       label = paste0("Gap: +", round(label_gap))),
            inherit.aes = FALSE, size = 5, fontface = "bold", color = "gray30") +
  scale_fill_manual(values = dem_wording_colors) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20), labels = function(x) paste0(x, "%")) +
  labs(title = "Democrats: \"Welfare\" vs. \"Assistance to the Poor\"",
       subtitle = "Percent saying the U.S. spends too much, by number of racially resentful answers",
       x = "Number of racially resentful answers (0-4)", y = "Percent saying \"too much\"", fill = NULL,
       caption = "Each person was randomly asked one of the two wordings. Source: General Social Survey 2008-2024") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 13),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "top")
DemLabelPlot
ggsave("Graph3b_WelfareLabelDemocrats.png", DemLabelPlot, width = 11, height = 6.5)

#Among Democrats the "welfare" penalty grows from 12 points (0 resentful answers) to 39 points (3 of 4)
#It dips to 31 at 4 of 4, but that's only 72 people per wording

#Graph 4: Effect of resentment holding ideology and year fixed (Republicans only)
#AI assisted: linear probability models, one per program
RepModels <- gss_long |>
  filter(party_recode == "Republican" & !is.na(resent_index) & !is.na(polviews))

welfare_model <- lm(too_much ~ resent_index + polviews + factor(year),
                    data = filter(RepModels, item == "natfare"), weights = wtssps)
poor_model <- lm(too_much ~ resent_index + polviews + factor(year),
                 data = filter(RepModels, item == "natfarey"), weights = wtssps)
socsec_model <- lm(too_much ~ resent_index + polviews + factor(year),
                   data = filter(RepModels, item == "natsoc"), weights = wtssps)
race_model <- lm(too_much ~ resent_index + polviews + factor(year),
                 data = filter(RepModels, item == "natrace"), weights = wtssps)

#Coefficient x 100 = percentage points per extra resentful answer, with 95% confidence intervals
RepCoefs <- tibble(program = c("Welfare", "Assistance to the poor", "Social Security", "Improving conditions\nof Black people"),
                   coef = c(coef(welfare_model)["resent_index"],
                            coef(poor_model)["resent_index"],
                            coef(socsec_model)["resent_index"],
                            coef(race_model)["resent_index"]) * 100,
                   se = c(summary(welfare_model)$coefficients["resent_index", 2],
                          summary(poor_model)$coefficients["resent_index", 2],
                          summary(socsec_model)$coefficients["resent_index", 2],
                          summary(race_model)$coefficients["resent_index", 2]) * 100)

RepCoefs <- RepCoefs |>
  mutate(low = coef - 1.96 * se,
         high = coef + 1.96 * se) |>
  arrange(coef) |>
  mutate(program = factor(program, levels = program))
RepCoefs

CoefPlot <- ggplot(RepCoefs, aes(x = coef, y = program)) +
  geom_vline(xintercept = 0, color = "gray50") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.2, linewidth = 1, color = "#CB454A", orientation = "y") +
  geom_point(size = 6, color = "#CB454A") +
  geom_text(aes(label = paste0(if_else(coef >= 0, "+", ""), round(coef, 1))), vjust = -1.2, size = 5) +
  scale_x_continuous(limits = c(-4, 16), breaks = seq(-4, 16, by = 2)) +
  labs(title = "Republicans: Racial Resentment and Spending Preference, Holding Ideology Constant",
       subtitle = "Change in percent saying the U.S. spends too much for each extra resentful answer. Survey year\n and ideology on a 7-point scale are held constant.",
       x = "Percentage-point change (95% confidence interval)", y = NULL,
       caption = "Regression holds self-described ideology and survey year constant.\nRepublicans, 2008-2024. Source: General Social Survey") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 22),
        plot.subtitle = element_text(hjust = 0.5, size = 13),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())
CoefPlot
ggsave("Graph4_ControlledEffect2.png", CoefPlot, width = 11, height = 6.5)

#Holding ideology and year fixed: +10.4 pts per resentful answer on welfare, +9.9 on Black people,
#+4.2 on the poor, and no effect on Social Security (-0.8, interval crosses 0)
#Graph 4b: Effect of resentment holding ideology and year fixed (Democrats only)
DemModels <- gss_long |>
  filter(party_recode == "Democrat" & !is.na(resent_index) & !is.na(polviews))

dem_welfare_model <- lm(too_much ~ resent_index + polviews + factor(year),
                        data = filter(DemModels, item == "natfare"), weights = wtssps)
dem_poor_model <- lm(too_much ~ resent_index + polviews + factor(year),
                     data = filter(DemModels, item == "natfarey"), weights = wtssps)
dem_socsec_model <- lm(too_much ~ resent_index + polviews + factor(year),
                       data = filter(DemModels, item == "natsoc"), weights = wtssps)
dem_race_model <- lm(too_much ~ resent_index + polviews + factor(year),
                     data = filter(DemModels, item == "natrace"), weights = wtssps)

DemCoefs <- tibble(program = c("Welfare", "Assistance to the poor", "Social Security", "Improving conditions\nof Black people"),
                   coef = c(coef(dem_welfare_model)["resent_index"],
                            coef(dem_poor_model)["resent_index"],
                            coef(dem_socsec_model)["resent_index"],
                            coef(dem_race_model)["resent_index"]) * 100,
                   se = c(summary(dem_welfare_model)$coefficients["resent_index", 2],
                          summary(dem_poor_model)$coefficients["resent_index", 2],
                          summary(dem_socsec_model)$coefficients["resent_index", 2],
                          summary(dem_race_model)$coefficients["resent_index", 2]) * 100)

DemCoefs <- DemCoefs |>
  mutate(low = coef - 1.96 * se,
         high = coef + 1.96 * se) |>
  arrange(coef) |>
  mutate(program = factor(program, levels = program))
DemCoefs

DemCoefPlot <- ggplot(DemCoefs, aes(x = coef, y = program)) +
  geom_vline(xintercept = 0, color = "gray50") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.2, linewidth = 1, color = "#2E74C0", orientation = "y") +
  geom_point(size = 6, color = "#2E74C0") +
  geom_text(aes(label = paste0(if_else(coef >= 0, "+", ""), round(coef, 1))), vjust = -1.2, size = 5) +
  scale_x_continuous(limits = c(-4, 16), breaks = seq(-4, 16, by = 2)) +
  labs(title = "Democrats: Racial Resentment and Spending Preference, Holding Ideology Constant",
       subtitle = "Change in percent saying the U.S. spends too much for each extra resentful answer. Survey year\n and ideology on a 7-point scale are held constant.",
       x = "Percentage-point change (95% confidence interval)", y = NULL,
       caption = "Regression holds self-described ideology and survey year constant.\nDemocrats, 2008-2024. Source: General Social Survey") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 13),
        plot.title.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())
DemCoefPlot
ggsave("Graph4b_ControlledEffectDemocrats1.png", DemCoefPlot, width = 11, height = 6.5)

#Holding ideology and year fixed: +7.7 pts per resentful answer on welfare, +4.7 on Black people,
#+2.1 on the poor, and no effect on Social Security (+0.3, interval crosses 0)
#Smaller than for Republicans on every program

#Graph 5: Map of "too much" welfare answers by state (white respondents only)
#GSS public file only has 9 Census divisions (state is restricted), so this uses ANES,
#which records each respondent's state
#ANES asks increase / same / decrease on "welfare programs" (VCF0894); "decreased" stands in for "too much"
#2008-2020 to line up with the GSS years (ANES has no 2024 in the cumulative file)
#White non-Hispanic respondents only (VCF0105a == 1), so differences between states
#aren't just differences in each state's racial makeup
library(sf)
library(tigris)    # for states() and shift_geometry()
library(ggthemes)  # for theme_map()

anes_states <- read_dta("/Users/edwardblaha/DataWrangling/Final/ANES 1948-2020 Cumulative/anes_timeseries_cdf_stata_20220916.dta",
                        col_select = c(VCF0004, VCF0009z, VCF0901b, VCF0894, VCF0105a, VCF0303))

anes_states <- anes_states |>
  zap_labels() |>
  filter(VCF0004 >= 2008 & VCF0105a == 1) |>
  mutate(welfare_decrease = case_when(
    VCF0894 == 3 ~ 1,
    VCF0894 %in% 1:2 ~ 0,
    VCF0894 %in% c(8, 9) ~ NA
  )) |>
  filter(!is.na(welfare_decrease) & VCF0901b != "99")

WelfareByState <- anes_states |>
  group_by(VCF0901b) |>
  summarise(share = weighted.mean(welfare_decrease, VCF0009z) * 100,
            n = n(),
            .groups = "drop")

#States with fewer than 50 white respondents are left gray (AK, HI, WY, VT, SD, DC, DE)
WelfareByState <- WelfareByState |>
  mutate(share = if_else(n < 50, NA, share))

WelfareByState |>
  arrange(desc(share)) |>
  print(n = 60)

#Census state boundaries, 50 states + DC
states_map <- states(cb = TRUE, year = 2020) |>
  filter(STUSPS %in% c(state.abb, "DC"))

welfare_map <- states_map |>
  left_join(WelfareByState, by = c("STUSPS" = "VCF0901b")) |>
  shift_geometry()

WelfareMapPlot <- ggplot(welfare_map) +
  geom_sf(aes(fill = share), color = "white") +
  #Scale starts above 0 so differences between states show up
  scale_fill_gradient(low = "#FBE3E3", high = "#9E1B1F", limits = c(30, 60),
                      oob = scales::squish, na.value = "gray80", labels = function(x) paste0(x, "%")) +
  labs(title = "Share of White Americans Who Want Federal Welfare Spending Decreased",
       subtitle = "White non-Hispanic respondents, by state, 2008-2020",
       fill = NULL,
       caption = "Gray: fewer than 50 white respondents (AK, HI, WY, VT, SD, DC, DE).\nWeighted. \"Decreased\" includes \"cut out entirely\" before 2012.\nSource: ANES Cumulative Data File 1948-2020") +
  theme_map(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5),
        legend.position = "bottom",
        legend.justification = "center",
        legend.key.width = unit(2, "cm"))
WelfareMapPlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph5_WelfareMap.png", WelfareMapPlot, width = 11, height = 7, bg = "white")

#Highest among white respondents: Louisiana (59%), Mississippi (58%), Alabama (51%), Georgia (50%), Texas (50%)
#Lowest: Washington (30%), Utah (34%), Oregon (34%), Idaho (35%)
#Deep South whites are the most opposed to welfare spending

#Graph 6: Welfare "decrease" share among white respondents vs. percent Black, by state
library(tidycensus)
library(ggrepel)   # for non-overlapping state labels

#2020 Census: total population, Black alone, and White alone non-Hispanic
#P2_005N = not Hispanic or Latino, White alone
#Minority % = everyone who is not White non-Hispanic (used in Graphs 7 and 8)
state_race <- get_decennial(geography = "state",
                            variables = c(total = "P1_001N", black = "P1_004N", white_nh = "P2_005N"),
                            year = 2020,
                            output = "wide") |>
  mutate(pct_black = black / total * 100,
         pct_minority = (total - white_nh) / total * 100) |>
  select(NAME, pct_black, pct_minority)

#Joining by full state name (ANES uses postal codes)
state_names <- tibble(STUSPS = c(state.abb, "DC"),
                      NAME = c(state.name, "District of Columbia"))

WelfareRace <- WelfareByState |>
  left_join(state_names, by = c("VCF0901b" = "STUSPS")) |>
  left_join(state_race, by = "NAME") |>
  filter(!is.na(share))
WelfareRace

cor(WelfareRace$share, WelfareRace$pct_black)
summary(lm(share ~ pct_black, data = WelfareRace))

WelfareRacePlot <- ggplot(WelfareRace, aes(x = pct_black, y = share)) +
  geom_smooth(method = "lm", se = TRUE, color = "gray40", fill = "gray85") +
  geom_point(size = 3, color = "#9E1B1F") +
  geom_text_repel(aes(label = VCF0901b), size = 3.5, color = "gray20") +
  scale_x_continuous(limits = c(0, 40), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(limits = c(0, 70), labels = function(x) paste0(x, "%")) +
  labs(title = "White Welfare Opposition and Black Population, by State",
       subtitle = "Share of white respondents wanting welfare spending decreased (ANES 2008-2020) vs. percent Black (2020 Census)",
       x = "Percent Black (state population)", y = "White respondents wanting\nwelfare spending decreased",
       caption = "Line is a linear fit. AK, HI, WY, VT, SD, DC, DE left out (fewer than 50 white respondents).\nSources: ANES Cumulative Data File 1948-2020; 2020 Census (Black alone)") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        plot.title.position = "plot",
        panel.grid.minor = element_blank())
WelfareRacePlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph6_WelfareVsPctBlack.png", WelfareRacePlot, width = 11, height = 7, bg = "white")

#Among white respondents there is a clear positive relationship: r = 0.59
#Each extra point of Black population goes with +0.38 pts more whites wanting welfare cut (p < 0.001)
#e.g. about 40% in states with almost no Black residents vs. about 53% in a state that is 35% Black
#Using all respondents hid this, because Black respondents in those states pull the share down
#State-level correlation only: it doesn't show that living near Black residents causes the opposition

#Graph 7 and 8: Same idea, split into white Democrats and white Republicans
#x-axis is total minority percent (Black, Hispanic, Asian, and all other non-white groups)
#Party from VCF0303 (leaners counted with their party)
#Cutoff lowered to 30 respondents per state: with 50, LA, MS, and AL drop out for Democrats
anes_states <- anes_states |>
  mutate(party_recode = case_when(
    VCF0303 == 1 ~ "Democrat",
    VCF0303 == 3 ~ "Republican",
    VCF0303 %in% c(0, 2) ~ NA
  ))

WelfareByStateParty <- anes_states |>
  filter(!is.na(party_recode)) |>
  group_by(party_recode, VCF0901b) |>
  summarise(share = weighted.mean(welfare_decrease, VCF0009z) * 100,
            n = n(),
            .groups = "drop") |>
  filter(n >= 30)

WelfareRaceParty <- WelfareByStateParty |>
  left_join(state_names, by = c("VCF0901b" = "STUSPS")) |>
  left_join(state_race, by = "NAME")

DemWelfareRace <- WelfareRaceParty |>
  filter(party_recode == "Democrat")
RepWelfareRace <- WelfareRaceParty |>
  filter(party_recode == "Republican")

#Which states are left out of each
setdiff(c(state.abb, "DC"), DemWelfareRace$VCF0901b)
setdiff(c(state.abb, "DC"), RepWelfareRace$VCF0901b)

cor(DemWelfareRace$share, DemWelfareRace$pct_minority)
summary(lm(share ~ pct_minority, data = DemWelfareRace))
cor(RepWelfareRace$share, RepWelfareRace$pct_minority)
summary(lm(share ~ pct_minority, data = RepWelfareRace))

#Graph 7: White Democrats
DemWelfareRacePlot <- ggplot(DemWelfareRace, aes(x = pct_minority, y = share)) +
  geom_smooth(method = "lm", se = TRUE, color = "gray40", fill = "gray85") +
  geom_point(size = 3, color = party_colors["Democrat"]) +
  geom_text_repel(aes(label = VCF0901b), size = 3.5, color = "gray20") +
  scale_x_continuous(limits = c(5, 70), breaks = seq(10, 70, 10), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(limits = c(0, 40), labels = function(x) paste0(x, "%")) +
  labs(title = "White Democrats: Wanting Welfare Cut, by State's Minority Population",
       subtitle = "Share of white Democrats who want welfare spending decreased",
       x = "Minority share of state population (everyone but White non-Hispanic)", y = "White Democrats wanting\nwelfare spending decreased",
       caption = "Line is a linear fit (r = -0.31, p = .05). Leaners counted as Democrats.\nStates with fewer than 30 white Democrats left out (AK, DE, HI, ME, MS, MT, ND, RI, SD, VT, WY).\nSources: ANES (2008-2020); 2020 Census") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        plot.title.position = "plot",
        panel.grid.minor = element_blank())
DemWelfareRacePlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph7_WelfareVsPctMinority_Democrats.png", DemWelfareRacePlot, width = 11, height = 7, bg = "white")

#White Democrats: opposition falls slightly as the minority share rises
#r = -0.31, slope = -0.15 pts per 1 pt minority (t = -2.03, df = 38, p = 0.0498), just significant at 0.05
#About 24% in the whitest states vs. about 16% in states that are 65% minority (CA)
#Mississippi has too few white Democrats (23) to include

#Graph 8: White Republicans
RepWelfareRacePlot <- ggplot(RepWelfareRace, aes(x = pct_minority, y = share)) +
  geom_smooth(method = "lm", se = TRUE, color = "gray40", fill = "gray85") +
  geom_point(size = 3, color = party_colors["Republican"]) +
  geom_text_repel(aes(label = VCF0901b), size = 3.5, color = "gray20") +
  scale_x_continuous(limits = c(5, 70), breaks = seq(10, 70, 10), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(limits = c(40, 80), labels = function(x) paste0(x, "%")) +
  labs(title = "White Republicans: Wanting Welfare Cut, by State's Minority Population",
       subtitle = "Share of white Republicans who want welfare spending decreased",
       x = "Minority share of state population (everyone but White non-Hispanic)", y = "White Republicans wanting\nwelfare spending decreased",
       caption = "Line is a linear fit (r = 0.39, p = .013). \nStates with fewer than 30 white Republicans left out (AK, DE, HI, ME, MT, NH, RI, SD, VT, WY, DC).\nSources: ANES (2008-2020); 2020 Census") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        plot.title.position = "plot",
        panel.grid.minor = element_blank())
RepWelfareRacePlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph8_WelfareVsPctMinority_Republicans.png", RepWelfareRacePlot, width = 11, height = 7, bg = "white")

#White Republicans: opposition rises with the minority share
#r = 0.39, slope = +0.22 pts per 1 pt minority (t = 2.62, df = 38, p = 0.013), significant at 0.05
#About 55% in the whitest states (WV) vs. about 67% in states that are 60-65% minority (TX, CA, NM)
#The two parties move in opposite directions: in more diverse states white Republicans want cuts more
#and white Democrats want cuts less, so the partisan gap among whites widens
#State-level correlation only (40 states each): it doesn't show that living near minorities causes the opposition


#Graph 8b: White Republicans, welfare opposition by distance from Mississippi
#Distance = miles between each state's center and Mississippi's center
#AI assisted: st_centroid and st_distance from sf, using an equal-area projection (EPSG 5070) so distances are in meters
state_centers <- states_map |>
  st_transform(5070) |>
  st_centroid()

ms_center <- state_centers |>
  filter(STUSPS == "MS")

state_distance <- state_centers |>
  mutate(miles_to_ms = as.numeric(st_distance(state_centers, ms_center)) / 1609.34) |>
  st_drop_geometry() |>
  select(STUSPS, miles_to_ms)

RepDistance <- RepWelfareRace |>
  left_join(state_distance, by = c("VCF0901b" = "STUSPS"))

cor.test(RepDistance$share, RepDistance$miles_to_ms)
summary(lm(share ~ miles_to_ms, data = RepDistance))

RepDistancePlot <- ggplot(RepDistance, aes(x = miles_to_ms, y = share)) +
  geom_smooth(method = "lm", se = TRUE, color = "gray40", fill = "gray85") +
  geom_point(size = 3, color = party_colors["Republican"]) +
  geom_text_repel(aes(label = VCF0901b), size = 3.5, color = "gray20") +
  scale_x_continuous(limits = c(0, 2000), labels = scales::comma) +
  scale_y_continuous(limits = c(40, 80), labels = function(x) paste0(x, "%")) +
  labs(title = "White Republicans: Wanting Welfare Cut, by Distance from Mississippi",
       subtitle = "Share of white Republicans who want welfare spending decreased",
       x = "Miles from Mississippi (center of state to center of state)", y = "White Republicans wanting\nwelfare spending decreased",
       caption = "Line is a linear fit (r = -0.27, p = .09).\nStates with fewer than 30 white Republicans left out (AK, DE, HI, ME, MT, NH, RI, SD, VT, WY, DC).\nSources: ANES (2008-2020); Census state boundaries") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        plot.title.position = "plot",
        panel.grid.minor = element_blank())
RepDistancePlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph8b_RepWelfareVsDistanceMS.png", RepDistancePlot, width = 11, height = 7, bg = "white")

#Closer to Mississippi goes with more opposition, but the link is weak and not significant
#r = -0.27, slope = -0.45 pts per 100 miles (t = -1.75, df = 38, p = 0.088)
#About 65% near Mississippi vs. about 56% at 1,900 miles (CA, OR, WA)
#Mississippi (71%) and Louisiana (71%) are high, but Alabama (58%) and Tennessee (59%) are not


#Graph 8c: Same as Graph 8, leaving out the 11 states that were in the Confederacy
confederacy <- c("AL", "AR", "FL", "GA", "LA", "MS", "NC", "SC", "TN", "TX", "VA")

RepNoConfed <- RepWelfareRace |>
  filter(!VCF0901b %in% confederacy)

cor.test(RepNoConfed$share, RepNoConfed$pct_minority)
summary(lm(share ~ pct_minority, data = RepNoConfed))

RepNoConfedPlot <- ggplot(RepNoConfed, aes(x = pct_minority, y = share)) +
  geom_smooth(method = "lm", se = TRUE, color = "gray40", fill = "gray85") +
  geom_point(size = 3, color = party_colors["Republican"]) +
  geom_text_repel(aes(label = VCF0901b), size = 3.5, color = "gray20") +
  scale_x_continuous(limits = c(5, 70), breaks = seq(10, 70, 10), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(limits = c(40, 80), labels = function(x) paste0(x, "%")) +
  labs(title = "White Republicans Outside the Former Confederacy",
       subtitle = "Share of white Republicans who want welfare spending decreased, by state's minority population",
       x = "Minority share of state population (everyone but White non-Hispanic)", y = "White Republicans wanting\nwelfare spending decreased",
       caption = "Line is a linear fit (r = 0.39, p = .036). Left out: the 11 Confederate states (AL, AR, FL, GA, LA, MS, NC, SC, TN, TX, VA)\nand states with fewer than 30 white Republicans (AK, DE, HI, ME, MT, NH, RI, SD, VT, WY, DC).\nSources: ANES (2008-2020); 2020 Census") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        plot.subtitle = element_text(hjust = 0.5, size = 11),
        plot.title.position = "plot",
        panel.grid.minor = element_blank())
RepNoConfedPlot
ggsave("/Users/edwardblaha/DataWrangling/Final/Graph8c_RepWelfareVsPctMinority_NoConfederacy.png", RepNoConfedPlot, width = 11, height = 7, bg = "white")

#Without the Confederate states the relationship is the same size: r = 0.39 (was 0.39 with them)
#slope = +0.21 pts per 1 pt minority (t = 2.21, df = 27, p = 0.036), still significant at 0.05 with 29 states
#So the Graph 8 pattern is not just the South: it holds in states that were never in the Confederacy (e.g. NM, CA, MD, NV)
