library(tidyverse)
library(knitr)


educ  <- read_csv("data/Education2023.csv",
                  locale = locale(encoding = "windows-1252"))
unemp <- read_csv("data/Unemployment2023.csv")

ba_name <- "Percent of adults with a bachelor's degree or higher, 2019-23"

educ_clean <- educ |>
  rename(fips = matches("fips")) |>
  mutate(fips = str_pad(as.character(fips), 5, pad = "0")) |>
  filter(Attribute == ba_name, !str_ends(fips, "000"), State != "PR") |>
  select(fips, pct_bachelors = Value)

unemp_clean <- unemp |>
  rename(fips = matches("fips"), county = matches("area")) |>
  mutate(fips = str_pad(as.character(fips), 5, pad = "0")) |>
  filter(Attribute %in% c("Unemployment_rate_2023", "Metro_2023"),
         !str_ends(fips, "000"), State != "PR") |>
  select(fips, State, county, Attribute, Value) |>
  pivot_wider(names_from = Attribute, values_from = Value) |>
  rename(unemp_rate = Unemployment_rate_2023, metro = Metro_2023)

stopifnot(!any(duplicated(educ_clean$fips)), !any(duplicated(unemp_clean$fips)))


joined <- inner_join(unemp_clean, educ_clean, by = "fips")

counties <- joined |>
  drop_na(unemp_rate, metro, pct_bachelors) |>
  mutate(metro = factor(metro, levels = c(0, 1), labels = c("Nonmetro", "Metro")))


tibble(
  Step = c("Education file, 50 states and DC", "Unemployment file, 50 states and DC",
           "After joining on FIPS code", "Final, complete data only"),
  Counties = c(nrow(educ_clean), nrow(unemp_clean), nrow(joined), nrow(counties))
) |>
  kable(format.args = list(big.mark = ","))

ggplot(counties, aes(unemp_rate)) +
  geom_histogram(binwidth = 0.5, fill = "steelblue", color = "white") +
  labs(x = "Unemployment rate, 2023 (%)", y = "Number of counties") +
  theme_minimal()


counties |>
  group_by(metro) |>
  summarise(n = n(), mean(unemp_rate), median(unemp_rate),
            mean(pct_bachelors), median(pct_bachelors)) |>
  kable(digits = 1,
        col.names = c("", "Counties", "Mean unemp.", "Median unemp.",
                      "Mean college", "Median college"))


ggplot(counties, aes(pct_bachelors, unemp_rate, color = metro)) +
  geom_point(alpha = 0.25, size = 1) +
  geom_smooth(method = "lm", formula = y ~ x) +
  labs(x = "Adults 25+ with a bachelor's degree or higher, 2019-23 (%)",
       y = "Unemployment rate, 2023 (%)", color = NULL) +
  theme_minimal() +
  theme(legend.position = "top")

model_main <- lm(unemp_rate ~ pct_bachelors + metro, data = counties)

model_trim <- lm(unemp_rate ~ pct_bachelors + metro,
                 data = filter(counties, unemp_rate <= 10))

bind_cols(
  Term = c("Intercept", "College graduates (%)", "Metro county"),
  as_tibble(coef(summary(model_main))[, 1:2]),
  as_tibble(confint(model_main))
) |>
  kable(digits = 3, col.names = c("Term", "Estimate", "Std. error", "95% CI low", "95% CI high"))

par(mfrow = c(1, 2))
plot(model_main, which = 1:2)