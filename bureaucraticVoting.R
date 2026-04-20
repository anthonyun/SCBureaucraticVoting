library(tidyverse)
  
mq = read.csv("justices.csv")
scdb = read.csv("scdb.csv")

#creating a table with the list of presidents to include appointee variable
unique(b2$justiceName)

appointing_president <- tibble(
  justiceName = c("WODouglas", "HLBlack", "FFrankfurter", 
                  "SFReed", "WBRutledge", "FMurphy",
                  "RHJackson", "HBurton", "FVinson",
                  "TCClark", "SMMinton", "EWarren",
                  "JHarlan2", "WJBrennan", "CEWhittaker",
                  "PPStewart", "BRWhite", "AJGoldberg",
                  "AFortas", "TMarshall", "WEBurger",
                  "HABlackmun", "LFPowell", "WHRehnquist",
                  "JPStevens", "SDOConnor", "AScalia",
                  "AMKennedy", "DHSouter", "CThomas",
                  "RBGinsburg", "SGBreyer", "JGRoberts",
                  "SAAlito", "SSotomayor", "EKagan",
                  "NMGorsuch", "BMKavanaugh", "ACBarrett",
                  "KBJackson"),
  appt_president = c("Roosevelt", "Roosevelt", "Roosevelt",
                     "Roosevelt", "Roosevelt", "Roosevelt",
                     "Roosevelt", "Truman", "Truman",
                     "Truman", "Truman", "Eisenhower",
                     "Eisenhower", "Eisenhower", "Eisenhower",
                     "Eisenhower", "Kennedy", "Kennedy",
                     "Johnson", "Johnson", "Nixon",
                     "Nixon", "Nixon", "Nixon",
                     "Ford", "Reagan", "Reagan",
                     "Reagan", "Bush41", "Bush41",
                     "Clinton", "Clinton", "Bush43",
                     "Bush43", "Obama", "Obama",
                     "Trump", "Trump", "Trump",
                     "Biden")
)

sitting_president <- tibble(
  term = 1946:2024,
  sitting_president = c(
    rep("Truman", 7),
    rep("Eisenhower", 8),
    rep("Kennedy", 3),
    rep("Johnson", 5),
    rep("Nixon", 6),
    rep("Ford", 2),
    rep("Carter", 4),
    rep("Reagan", 8),
    rep("Bush41", 4),
    rep("Clinton", 8),
    rep("Bush43", 8),
    rep("Obama", 8),
    rep("Trump", 4),
    rep("Biden", 4)
  )
)

b1 = merge(mq, scdb, by = c("justiceName", "term"))

agency_cases <- b1 |> 
  filter(!is.na(adminAction))
#This variable pertains to administrative agency activity occurring prior to the onset of litigation.
#Note that the activity may involve an administrative official as well as that of an agency.

agency_cases_STRICT <- b1 |> 
  filter(issue %in% c(90120, 130015, 130010))
#90120 = judicial review of administrative agency's or administrative official's actions and procedures
#130015 = executive authority vis-a-vis congress or the states
#130010 legislative veto
#note - this would literally like miss chevron. purely structural.

indepList = c(12,15,32,38,41,43,44,47,49,52,54,57,66,82,83,85,92,96,105,113)

agency_cases_STRICT <- agency_cases_STRICT |>
  mutate(indep = if_else(adminAction %in% indepList, 1, 0))

b3 <- agency_cases |>
  mutate(
    # government is petitioner if petitioner code is a federal agency
    # use adminAction as proxy - if non-null, agency is involved
    # but more directly: did the pro-government side win?
    gov_petitioner = petitioner %in% c(27, 28, 16, 24, 26, 29, 30, 
                                       63, 64, 71, 108, 4, 25),
    gov_won = case_when(
      gov_petitioner == TRUE  & partyWinning == 1 ~ 1,
      gov_petitioner == FALSE & partyWinning == 0 ~ 1,
      TRUE ~ 0
    ),
    votedgovwin = case_when(
      majority == 2 & gov_won == 1 ~ 1,  # majority voted pro-agency, justice agreed
      majority == 2 & gov_won == 0 ~ 0,  # majority voted anti-agency, justice agreed
      majority == 1 & gov_won == 1 ~ 0,  # majority voted pro-agency, justice dissented
      majority == 1 & gov_won == 0 ~ 1   # majority voted anti-agency, justice dissented
    ),
    gov_pet_binary = if_else(
      gov_petitioner == TRUE, 1, 0
    ),
    post_reagan = if_else(term > 1980, 1, 0)
  )

b3 <- b3 |>
  left_join(appointing_president, by = "justiceName") |>
  left_join(sitting_president, by = "term") |>
  mutate(
    appointed_by_sitting = as.integer(appt_president == sitting_president)
  )

b3model = lm(votedgovwin ~ post_mn + post_reagan + post_mn*post_reagan + indep + gov_pet_binary + appointed_by_sitting, data = b3)
summary(b3model)

b3_plot <- b3 |>
  mutate(ideology = ifelse(post_mn > 0, "Conservative", "Liberal")) |>
  group_by(term, ideology) |>
  summarise(mean_gov_win = mean(votedgovwin, na.rm = TRUE),
            n = n(),
            .groups = "drop")

ggplot(b3_plot, aes(x = term, y = mean_gov_win,
                    color = ideology, group = ideology)) +
  geom_line(alpha = 0.4) +
  geom_smooth(method = "loess", se = TRUE, alpha = 0.2) +
  geom_vline(xintercept = 1981, linetype = "dashed", color = "gray40") +
  annotate("text", x = 1982, y = 0.95, label = "Reagan",
           hjust = 0, color = "gray40", size = 3) +
  scale_color_manual(values = c("Conservative" = "red", "Liberal" = "blue")) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(
    title = str_wrap("Pro-Government Voting Over Time by Ideology", width = 35),
    x = "Term",
    y = "Proportion Pro-Government Votes",
    color = "Justice Ideology"
  ) +
  theme_minimal()


#############Testing of coding cases using claude########
# After AI-coding a case-level file with pro_agency column (1/0, 2 for dropped cases)
#case_codes <- read.csv("admin_law_cases_coded.csv")

# Merge back to justice-level
b2 <- agency_cases_STRICT |>
  left_join(case_codes |> select(caseName, pro_agency), by = "caseName") |>
  mutate(
    justice_pro_agency = case_when(
      majority == 2 & pro_agency == 1 ~ 1,  # majority voted pro-agency, justice agreed
      majority == 2 & pro_agency == 0 ~ 0,  # majority voted anti-agency, justice agreed
      majority == 1 & pro_agency == 1 ~ 0,  # majority voted pro-agency, justice dissented
      majority == 1 & pro_agency == 0 ~ 1   # majority voted anti-agency, justice dissented
    ),
    gov_petitioner = petitioner %in% c(27, 28, 16, 24, 26, 29, 30, 
                                       63, 64, 71, 108, 4, 25),
    gov_won = case_when(
      gov_petitioner == TRUE  & partyWinning == 1 ~ 1,
      gov_petitioner == FALSE & partyWinning == 0 ~ 1,
      TRUE ~ 0
    ),
    gov_pet_binary = if_else(
      gov_petitioner == TRUE, 1, 0
    ),
    post_reagan = if_else(term > 1980, 1, 0)
  )

b2 <- b2 |>
  left_join(appointing_president, by = "justiceName") |>
  left_join(sitting_president, by = "term") |>
  mutate(
    appointed_by_sitting = as.integer(appt_president == sitting_president)
  )

testmodel = lm(justice_pro_agency ~ post_mn + post_reagan + post_mn*post_reagan + indep + gov_pet_binary + appointed_by_sitting, data = b2)
summary(testmodel)

b2_plot <- b2 |>
  filter(justice_pro_agency != 2) |>  # drop procedural cases if you haven't already
  mutate(ideology = ifelse(post_mn > 0, "Conservative", "Liberal")) |>
  group_by(term, ideology) |>
  summarise(mean_pro_agency = mean(justice_pro_agency, na.rm = TRUE),
            n = n(),
            .groups = "drop")

ggplot(b2_plot, aes(x = term, y = mean_pro_agency, 
                    color = ideology, group = ideology)) +
  geom_line(alpha = 0.2) +
  geom_smooth(method = "loess", se = TRUE, alpha = 0.2) +
  geom_vline(xintercept = 1981, linetype = "dashed", color = "gray40") +
  annotate("text", x = 1982, y = 0.95, label = "Reagan", 
           hjust = 0, color = "gray40", size = 3) +
  scale_color_manual(values = c("Conservative" = "red", "Liberal" = "blue")) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(
    title = str_wrap("Pro-Agency Voting Over Time by Ideology", width = 35),
    x = "Term",
    y = "Proportion Pro-Agency Votes",
    color = "Justice Ideology"
  ) +
  theme_minimal()

##########exporting regression results into table
install.packages(c("insight", "parameters", "performance", 
                   "bayestestR", "datawizard", "tables"),
                 type = "binary")
options(repos = c(CRAN = "https://cloud.r-project.org"))
install.packages(c("parameters", "bayestestR", "datawizard"), 
                 type = "binary")
install.packages("modelsummary", type = "binary")
install.packages("pandoc", type = "binary")
library(pandoc)
library(modelsummary)
modelsummary(
  list("Government Win" = b3model, "Pro-Agency" = testmodel),
  coef_rename = c("post_mn" = "MQ Score",
                  "post_reagan" = "Post-Reagan",
                  "post_mn:post_reagan" = "MQ Score x Post-Reagan",
                  "indep" = "Independent Agency",
                  "gov_pet_binary" = "Government Petitioner",
                  "appointed_by_sitting" = "Appointed by the Sitting President"),
  stars = TRUE,
  gof_map = c("nobs", "r.squared"),
  output = "bureau_regression_table.docx"
)

###################### t-test analysis #####################3

b2 <- b2 |>
  mutate(
    decade = case_when(
      term < 1960 ~ "1946-1959",
      term < 1970 ~ "1960s",
      term < 1980 ~ "1970s",
      term < 1990 ~ "1980s",
      term < 2000 ~ "1990s",
      term < 2010 ~ "2000s",
      TRUE        ~ "2010s+"
    ),
    ideology = if_else(post_mn > 0, "Conservative", "Liberal")
  )

# Mean pro-agency by decade and ideology with confidence intervals
decade_summary <- b2 |>
  group_by(decade, ideology) |>
  summarise(
    mean_pro = mean(justice_pro_agency, na.rm = TRUE),
    se = sd(justice_pro_agency, na.rm = TRUE) / sqrt(n()),
    n = n(),
    .groups = "drop"
  ) |>
  mutate(
    ci_low  = mean_pro - 1.96 * se,
    ci_high = mean_pro + 1.96 * se
  )

print(decade_summary)

decade_summary <- decade_summary |>
  mutate(decade = factor(decade, levels = c("1946-1959", "1960s", "1970s", 
                                            "1980s", "1990s", "2000s", 
                                            "2010s+")))
decade_n <- decade_summary |>
  group_by(decade) |>
  summarise(total_n = sum(n), .groups = "drop")

ggplot(decade_summary, aes(x = decade, y = mean_pro, 
                           fill = ideology, group = ideology)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), 
           width = 0.7) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high),
                position = position_dodge(width = 0.8),
                width = 0.25) +
  geom_text(data = decade_n, 
            aes(x = decade, y = 1.02, label = paste0("n=", total_n),
                group = NULL, fill = NULL),
            size = 2.5, color = "gray30") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray40") +
  scale_fill_manual(values = c("Conservative" = "lightcoral", "Liberal" = "lightblue")) +
  scale_y_continuous(limits = c(0, 1.08), labels = scales::percent) +
  labs(
    title = str_wrap("Pro-Agency Voting by Ideology and Decade", width = 50),
    x = "Decade",
    y = "Proportion Pro-Agency Votes",
    fill = "Justice Ideology",
    caption = "Error bars = 95% confidence intervals. n = total justice-votes per decade."
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

######################## analyzing by year, lots of noise.
library(broom)
library(purrr)

yearly_tests <- b2 |>
  filter(!is.na(justice_pro_agency)) |>
  nest_by(term) |>
  mutate(model = list(
    tidy(lm(justice_pro_agency ~ ideology, data = data))
  )) |>
  unnest(model, names_sep = "_") |>
  filter(model_term == "ideologyLiberal") |>
  select(term, estimate = model_estimate, 
         std.error = model_std.error, 
         p.value = model_p.value)

yearly_tests <- yearly_tests |>
  filter(!is.infinite(std.error), !is.nan(std.error), std.error < 1)


ggplot(yearly_tests, aes(x = term, y = estimate)) +
  geom_line() +
  geom_ribbon(aes(ymin = estimate - 1.96 * std.error,
                  ymax = estimate + 1.96 * std.error),
              alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_vline(xintercept = 1981, linetype = "dashed", color = "red") +
  annotate("text", x = 1982, y = max(yearly_tests$estimate, na.rm = TRUE), 
           label = "Reagan", hjust = 0, color = "red", size = 3) +
  labs(
    title = str_wrap("Liberal-Conservative Gap in Pro-Agency Voting Over Time", width = 50),
    x = "Term",
    y = "Estimated Gap (Liberal - Conservative)",
    caption = "Shaded area = 95% confidence interval.\nNegative values = conservatives more pro-agency.\nPositive values = liberals more pro-agency."
  ) +
  theme_minimal()





