install.packages("haven")
install.packages("dplyr")
library(haven)
library(dplyr)

df <- read_dta("ZA7503_v3-0-0.dta/ZA7503_v3-0-0.dta")
dim(df)

# які з цих змінних є у файлі?
intersect(c("c_abrv", "country", "cntry_AN", "S003", "S020", "year", "wave"), names(df))
# 1. Як у файлі підписана країна (S003 має підписи значень)
head(as_factor(df$S003))

# 2. Знайти Нідерланди за підписом
nl_code <- unique(df$S003[grepl("Netherlands", as.character(as_factor(df$S003)))])
nl_code

# 3. Відфільтрувати і подивитися, які роки опитувань є
nl <- df %>% filter(S003 %in% nl_code)
dim(nl)
table(nl$S020)
intersect(c("A006", "A007", "F025", "F028", "F034", "X002", "X003", "X003R", "X002_02"), names(df))
vars <- c("A006", "A007", "F025", "F028", "F034", "X002", "X003", "X002_02")

for (v in vars) {
  cat("\n====", v, ":", attr(nl[[v]], "label"), "\n")
  print(attr(nl[[v]], "labels"))
  print(table(nl$S020, nl[[v]], useNA = "ifany"))
}
lab <- sapply(df, function(x) { l <- attr(x, "label"); if (is.null(l)) NA_character_ else l })
lab[grepl("God|believe|life after death|heaven|hell", lab, ignore.case = TRUE)]
v <- "F050"   # замініть на знайдений код
print(attr(nl[[v]], "labels"))
print(table(nl$S020, nl[[v]], useNA = "ifany"))
nl2 <- nl %>%
  transmute(
    wave     = S020,
    birth    = ifelse(as.numeric(X002) > 0, as.numeric(X002), NA),
    belong   = case_when(as.numeric(F025) < 0 ~ NA_real_,
                         as.numeric(F025) == 0 ~ 0, TRUE ~ 1),
    practice = case_when(as.numeric(F028) < 0 ~ NA_real_,
                         as.numeric(F028) <= 3 ~ 1, TRUE ~ 0),  # раз на місяць і частіше
    cohort   = cut(birth, breaks = c(-Inf, 1937, 1947, 1957, 1967, 1977, 1987, Inf),
                   labels = c("≤1937", "1938-47", "1948-57", "1958-67",
                              "1968-77", "1978-87", "1988+"))
  )

tab <- nl2 %>%
  filter(!is.na(cohort)) %>%
  group_by(wave, cohort) %>%
  summarise(n = n(),
            belong   = round(100 * mean(belong, na.rm = TRUE), 1),
            practice = round(100 * mean(practice, na.rm = TRUE), 1),
            .groups = "drop")
print(tab, n = 50)
for (v in c("F050", "F063")) {
  cat("\n====", v, ":", attr(nl[[v]], "label"), "\n")
  print(attr(nl[[v]], "labels"))
  print(table(nl$S020, nl[[v]], useNA = "ifany"))
}
nl2 <- nl %>%
  transmute(
    wave     = as.numeric(S020),
    birth    = ifelse(as.numeric(X002) > 0, as.numeric(X002), NA),
    believe  = case_when(as.numeric(F050) < 0 ~ NA_real_,
                         as.numeric(F050) == 1 ~ 1, TRUE ~ 0),
    belong   = case_when(as.numeric(F025) < 0 ~ NA_real_,
                         as.numeric(F025) == 0 ~ 0, TRUE ~ 1),
    practice = case_when(as.numeric(F028) < 0 ~ NA_real_,
                         as.numeric(F028) <= 3 ~ 1, TRUE ~ 0),
    cohort   = cut(birth, breaks = c(-Inf, 1937, 1947, 1957, 1967, 1977, 1987, Inf),
                   labels = c("≤1937", "1938-47", "1948-57", "1958-67",
                              "1968-77", "1978-87", "1988+"))
  )

tab <- nl2 %>%
  filter(!is.na(cohort)) %>%
  group_by(wave, cohort) %>%
  summarise(n_believe  = sum(!is.na(believe)),
            believe    = round(100 * mean(believe,  na.rm = TRUE), 1),
            n_belong   = sum(!is.na(belong)),
            belong     = round(100 * mean(belong,   na.rm = TRUE), 1),
            n_practice = sum(!is.na(practice)),
            practice   = round(100 * mean(practice, na.rm = TRUE), 1),
            .groups = "drop")

print(tab, n = 50)
write.csv(tab, "tab_cohort_wave.csv", row.names = FALSE)

# загальні частки по хвилях (всі когорти разом), для довідки
nl2 %>% group_by(wave) %>%
  summarise(believe = round(100*mean(believe, na.rm=TRUE),1),
            belong  = round(100*mean(belong,  na.rm=TRUE),1),
            practice= round(100*mean(practice,na.rm=TRUE),1))
dims <- c("believe", "belong", "practice")

d <- nl %>%
  transmute(
    wave     = as.numeric(S020),
    birth    = ifelse(as.numeric(X002) > 0, as.numeric(X002), NA),
    age      = ifelse(as.numeric(X003) > 0, as.numeric(X003), NA),
    believe  = case_when(as.numeric(F050) < 0 ~ NA_real_, as.numeric(F050) == 1 ~ 1, TRUE ~ 0),
    belong   = case_when(as.numeric(F025) < 0 ~ NA_real_, as.numeric(F025) == 0 ~ 0, TRUE ~ 1),
    practice = case_when(as.numeric(F028) < 0 ~ NA_real_, as.numeric(F028) <= 3 ~ 1, TRUE ~ 0)
  )

fit_one <- function(dat, y) {
  dat$y <- dat[[y]]
  dat <- dat[!is.na(dat$y) & !is.na(dat$birth), ]
  dat$b <- (dat$birth - 1950) / 10
  dat$p <- (dat$wave - 2000) / 10
  glm(y ~ b + p, family = binomial, data = dat)
}

pred_share <- function(m, births, year) {
  nd <- data.frame(b = (births - 1950) / 10, p = (year - 2000) / 10)
  mean(predict(m, nd, type = "response"))
}

run_forecast <- function(dat, births, scen, B = 500) {
  out <- list()
  for (i in 1:B) {
    bs <- dat %>% group_by(wave) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
    for (y in dims) {
      m <- fit_one(bs, y)
      for (s in names(scen)) {
        out[[length(out) + 1]] <- data.frame(
          dim = y, scenario = s,
          share = 100 * pred_share(m, pmin(births, scen[[s]]$cap), scen[[s]]$year))
      }
    }
  }
  bind_rows(out) %>%
    group_by(dim, scenario) %>%
    summarise(low = quantile(share, .05), mid = median(share),
              high = quantile(share, .95), .groups = "drop")
}
set.seed(1)
age17   <- d$age[d$wave == 2017 & !is.na(d$age)]
births36 <- 2036 - age17

scen36 <- list(
  "Fast decline" = list(year = 2036,   cap = Inf),
  "Central"      = list(year = 2026.5, cap = Inf),
  "Plateau"      = list(year = 2017,   cap = 1999)
)

fc36 <- run_forecast(d, births36, scen36)
print(fc36)

fc36 %>% group_by(dim) %>%
  summarise(range_low = round(min(low), 1), range_high = round(max(high), 1))
write.csv(fc36, "forecast_2036.csv", row.names = FALSE)
train    <- d %>% filter(wave <= 2008)
births17 <- d$birth[d$wave == 2017 & !is.na(d$birth)]
cap_bc   <- max(train$birth, na.rm = TRUE)

scenBC <- list(
  "Fast decline" = list(year = 2017,   cap = Inf),
  "Central"      = list(year = 2012.5, cap = Inf),
  "Plateau"      = list(year = 2008,   cap = cap_bc)
)

bc17 <- run_forecast(train, births17, scenBC, B = 300)

obs17 <- d %>% filter(wave == 2017) %>%
  summarise(across(all_of(dims), ~ 100 * mean(.x, na.rm = TRUE))) %>%
  tidyr::pivot_longer(everything(), names_to = "dim", values_to = "observed")

bc17 %>% left_join(obs17, by = "dim") %>%
  mutate(miss_pp = round(mid - observed, 1),
         inside_range = observed >= low & observed <= high) %>%
  print()
dims <- c("believe", "belong", "practice")

d <- nl %>%
  transmute(
    wave     = as.numeric(S020),
    birth    = ifelse(as.numeric(X002) > 0, as.numeric(X002), NA),
    age      = ifelse(as.numeric(X003) > 0, as.numeric(X003), NA),
    believe  = case_when(as.numeric(F050) < 0 ~ NA_real_, as.numeric(F050) == 1 ~ 1, TRUE ~ 0),
    belong   = case_when(as.numeric(F025) < 0 ~ NA_real_, as.numeric(F025) == 0 ~ 0, TRUE ~ 1),
    practice = case_when(as.numeric(F028) < 0 ~ NA_real_, as.numeric(F028) <= 3 ~ 1, TRUE ~ 0)
  )

fit_one <- function(dat, y) {
  dat$y <- dat[[y]]
  dat <- dat[!is.na(dat$y) & !is.na(dat$birth), ]
  dat$b <- (dat$birth - 1950) / 10
  dat$p <- (dat$wave - 2000) / 10
  glm(y ~ b + p, family = binomial, data = dat)
}

pred_share <- function(m, births, year) {
  nd <- data.frame(b = (births - 1950) / 10, p = (year - 2000) / 10)
  mean(predict(m, nd, type = "response"))
}

run_forecast <- function(dat, births, scen, B = 500) {
  out <- list()
  for (i in 1:B) {
    bs <- dat %>% group_by(wave) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
    for (y in dims) {
      m <- fit_one(bs, y)
      for (s in names(scen)) {
        out[[length(out) + 1]] <- data.frame(
          dim = y, scenario = s,
          share = 100 * pred_share(m, pmin(births, scen[[s]]$cap), scen[[s]]$year))
      }
    }
  }
  bind_rows(out) %>%
    group_by(dim, scenario) %>%
    summarise(low = quantile(share, .05), mid = median(share),
              high = quantile(share, .95), .groups = "drop")
}
set.seed(1)
age17   <- d$age[d$wave == 2017 & !is.na(d$age)]
births36 <- 2036 - age17

scen36 <- list(
  "Fast decline" = list(year = 2036,   cap = Inf),
  "Central"      = list(year = 2026.5, cap = Inf),
  "Plateau"      = list(year = 2017,   cap = 1999)
)

fc36 <- run_forecast(d, births36, scen36)
print(fc36)

fc36 %>% group_by(dim) %>%
  summarise(range_low = round(min(low), 1), range_high = round(max(high), 1))
write.csv(fc36, "forecast_2036.csv", row.names = FALSE)
train    <- d %>% filter(wave <= 2008)
births17 <- d$birth[d$wave == 2017 & !is.na(d$birth)]
cap_bc   <- max(train$birth, na.rm = TRUE)

scenBC <- list(
  "Fast decline" = list(year = 2017,   cap = Inf),
  "Central"      = list(year = 2012.5, cap = Inf),
  "Plateau"      = list(year = 2008,   cap = cap_bc)
)

bc17 <- run_forecast(train, births17, scenBC, B = 300)

obs17 <- d %>% filter(wave == 2017) %>%
  summarise(across(all_of(dims), ~ 100 * mean(.x, na.rm = TRUE))) %>%
  tidyr::pivot_longer(everything(), names_to = "dim", values_to = "observed")

bc_result <- bc17 %>% left_join(obs17, by = "dim") %>%
  mutate(miss_pp = round(mid - observed, 1),
         inside_range = observed >= low & observed <= high) %>%
  print()
write.csv(bc_result, "backcast_2017.csv", row.names = FALSE)
setwd("~/Downloads/Sociology religion data")
library(dplyr)
by_wave <- d %>%
  group_by(wave) %>%
  summarise(across(c(believe, belong, practice),
                   ~ round(100 * mean(.x, na.rm = TRUE), 1)))
print(by_wave)
write.csv(by_wave, "shares_by_wave.csv", row.names = FALSE)
# Graphs for "Religion in the Netherlands, 2036"
# Reads the CSV files produced by analysis.R, so it can run on its own.
# Working directory must be the folder that contains those CSV files.

library(ggplot2)
library(dplyr)
library(tidyr)

needed <- c("tab_cohort_wave.csv", "shares_by_wave.csv", "forecast_2036.csv")
missing_files <- needed[!file.exists(needed)]
if (length(missing_files) > 0) {
  stop("Missing files in ", getwd(), ": ", paste(missing_files, collapse = ", "),
       ". Set the working directory or run analysis.R first.")
}

tab     <- read.csv("tab_cohort_wave.csv", check.names = FALSE)
by_wave <- read.csv("shares_by_wave.csv")
fc36    <- read.csv("forecast_2036.csv")

dim_levels <- c("believe", "belong", "practice")
dim_labels <- c("Believing", "Belonging", "Practice")

tab$cohort <- factor(tab$cohort,
                     levels = c("<=1937", "1938-47", "1948-57", "1958-67",
                                "1968-77", "1978-87", "1988+"))

# ---- Figure 1: cohorts over the waves (cells with n < 30 omitted) ---------
long <- bind_rows(
  tab %>% transmute(wave, cohort, dim = "believe",  share = believe,  n = n_believe),
  tab %>% transmute(wave, cohort, dim = "belong",   share = belong,   n = n_belong),
  tab %>% transmute(wave, cohort, dim = "practice", share = practice, n = n_practice)
) %>%
  filter(n >= 30) %>%
  mutate(dim = factor(dim, levels = dim_levels, labels = dim_labels))

fig1 <- ggplot(long, aes(x = wave, y = share, colour = cohort, group = cohort)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ dim) +
  scale_x_continuous(breaks = c(1981, 1990, 1999, 2008, 2017)) +
  labs(title = "Religion in the Netherlands by birth cohort, 1981-2017",
       x = "Survey year", y = "% of respondents", colour = "Born",
       caption = "Source: EVS Trend File 1981-2017 (ZA7503). Cells with n < 30 omitted.") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(fig1)
ggsave("fig1_cohorts.png", fig1, width = 10, height = 4.5, dpi = 300)

# ---- Figure 2: observed shares and 2036 forecast range ---------------------
obs <- by_wave %>%
  pivot_longer(cols = all_of(dim_levels), names_to = "dim", values_to = "share") %>%
  mutate(dim = factor(dim, levels = dim_levels, labels = dim_labels))

rng <- fc36 %>%
  group_by(dim) %>%
  summarise(low  = min(low),
            high = max(high),
            mid  = mid[scenario == "Central"],
            .groups = "drop") %>%
  mutate(dim = factor(dim, levels = dim_levels, labels = dim_labels))

fig2 <- ggplot() +
  geom_line(data = obs, aes(x = wave, y = share)) +
  geom_point(data = obs, aes(x = wave, y = share)) +
  geom_linerange(data = rng, aes(x = 2036, ymin = low, ymax = high),
                 linewidth = 4, alpha = 0.35) +
  geom_point(data = rng, aes(x = 2036, y = mid), shape = 18, size = 3) +
  facet_wrap(~ dim) +
  scale_x_continuous(breaks = c(1981, 1999, 2017, 2036)) +
  labs(title = "Religion in the Netherlands: observed and 2036 forecast range",
       x = "Year", y = "% of adults",
       caption = paste("Bar = range across three scenarios; diamond = central scenario.",
                       "The back-cast suggests the true uncertainty is wider, skewed downward.")) +
  theme_minimal()

print(fig2)
ggsave("fig2_forecast.png", fig2, width = 10, height = 4.5, dpi = 300)