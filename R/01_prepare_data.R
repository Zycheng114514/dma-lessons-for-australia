# 01_prepare_data.R
# Reads the raw files in data/raw and writes the tidy tables in data/processed that the
# dashboard (index.qmd) and the slides (slides.qmd) use. Run from the project folder:
#   Rscript R/01_prepare_data.R

packages <- c("tidyverse", "readxl", "rnaturalearth", "rnaturalearthdata")
install.packages(setdiff(packages, rownames(installed.packages())),
                 repos = "https://cloud.r-project.org")
library(tidyverse)
library(readxl)
library(rnaturalearth)

dir.create("data/processed", showWarnings = FALSE)
policy_date <- as.Date("2024-03-07")  # DMA obligations apply

# 1. Contestability Index ---------------------------------------------------------------
# One row per score: legal (de jure) and market (de facto) layers
index <- read_csv("data/raw/contestability_index/contestability_index.csv", show_col_types = FALSE)

jurisdictions <- c(EU = "EU", DE = "Germany", JP = "Japan", TR = "Turkey", CN = "China",
                   KR = "South Korea", US = "United States", UK = "United Kingdom", AU = "Australia")
markets <- c(google_search = "Google Search", apple_ios_appstore = "Apple App Store",
             google_play = "Google Play")

index <- index %>%
  mutate(place = if_else(level == "jurisdiction", jurisdictions[jurisdiction], markets[unit_id]),
         dimension = recode(dimension, "User Mobility & Switching" = "User switching",
                            "Rival Access & Distribution" = "Rival access",
                            "Platform Neutrality & Non-Discrimination" = "Neutrality",
                            "Data, Interoperability & Infrastructure Access" = "Data and interoperability"))

# Index = mean of the four dimension scores, each the mean of its scored items
index %>%
  group_by(layer, level, place, period, observed, dimension_id) %>%
  summarise(score = mean(score, na.rm = TRUE), .groups = "drop_last") %>%
  summarise(index = mean(score), .groups = "drop") %>%
  write_csv("data/processed/index_scores.csv")

# Legal scores: nine jurisdictions in mid-2026 and two EU markets before the DMA
index %>%
  filter(layer == "de_jure") %>%
  select(level, place, period, observed, dimension_id, dimension, mechanism_id, mechanism,
         score, existence, scope, enforceability, basis = instrument_basis, pipeline, rationale) %>%
  write_csv("data/processed/legal_scores.csv")

# Market scores: three EU markets, December 2023 and July 2026, side by side
index %>%
  filter(layer == "de_facto") %>%
  select(place, period, dimension_id, dimension, mechanism_id, mechanism, status, score, rationale) %>%
  pivot_wider(names_from = period, values_from = c(status, score, rationale)) %>%
  transmute(market = place, dimension_id, dimension, mechanism_id, mechanism,
            status = status_current, before = score_baseline, after = score_current,
            evidence = rationale_current) %>%
  write_csv("data/processed/market_scores.csv")

# 2. Statcounter and Eurostat ----------------------------------------------------------
eu27 <- c("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "GR",
          "HU", "IE", "IT", "LV", "LT", "LU", "MT", "NL", "PL", "PT", "RO", "SK",
          "SI", "ES", "SE")
rest_of_europe <- c("NO", "IS", "CH", "GB", "AL", "BA", "ME", "MK", "RS", "XK", "MD", "UA",
                    "BY", "RU", "TR", "GE", "AM", "AZ")
outside_europe <- c("AU", "US", "JP", "KR", "CA")

# One csv per country and series, country code at the end of the file name
read_statcounter <- function(series, column) {
  list.files("data/raw/statcounter", series, full.names = TRUE) %>%
    map_dfr(~ read_csv(.x, show_col_types = FALSE) %>%
              transmute(iso2 = str_sub(basename(.x), -6, -5), month = Date, value = .data[[column]]))
}
safari <- read_statcounter("mobile_browser", "Safari") %>% rename(safari = value)
ios <- read_statcounter("mobile_os", "iOS") %>% rename(ios = value)
google <- read_statcounter("search_engine", "Google") %>% rename(google = value)

# Kosovo is all zeros until Statcounter starts covering it in June 2022.
# Search shares exist only for the EU and eight comparison countries.
monthly <- inner_join(safari, ios, by = c("iso2", "month")) %>%
  left_join(google, by = c("iso2", "month")) %>%
  filter(ios > 0) %>%
  mutate(date = ym(month))

# EU-27 average weighted by population x internet use. No 2026 weights yet, so 2026 uses 2025.
population <- read_csv("data/raw/eurostat/demo_pjan.csv", show_col_types = FALSE) %>%
  transmute(iso2 = if_else(geo == "EL", "GR", geo), year = TIME_PERIOD, population = OBS_VALUE)
internet <- read_csv("data/raw/eurostat/isoc_ci_ifp_iu.csv", show_col_types = FALSE) %>%
  transmute(iso2 = if_else(geo == "EL", "GR", geo), year = TIME_PERIOD, internet = OBS_VALUE)

eu <- monthly %>%
  filter(iso2 %in% eu27) %>%
  mutate(year = pmin(year(date), 2025)) %>%
  left_join(population, by = c("iso2", "year")) %>%
  left_join(internet, by = c("iso2", "year")) %>%
  group_by(date) %>%
  summarise(across(c(safari, ios, google), ~ weighted.mean(.x, population * internet))) %>%
  mutate(iso2 = "EU27", month = format(date, "%Y-%m"))

# Country names from Natural Earth (Australia, not its island territories)
country_names <- ne_countries(scale = 50, returnclass = "sf") %>%
  sf::st_drop_geometry() %>%
  slice_max(pop_est, n = 1, by = iso_a2_eh) %>%
  transmute(iso2 = iso_a2_eh,
            name = recode(admin, "Republic of Serbia" = "Serbia", "Aland" = "Åland",
                          "United States of America" = "United States", "Vatican" = "Vatican City",
                          "Bosnia and Herzegovina" = "Bosnia and Herz.")) %>%
  add_row(iso2 = "EU27", name = "EU-27")

# Safari ratio = 100 x Safari share / iOS share: roughly Safari's share of iPhone browsing
country_month <- bind_rows(monthly, eu) %>%
  left_join(country_names, by = "iso2") %>%
  mutate(group = case_when(iso2 == "EU27" ~ "EU-27 average",
                           iso2 %in% eu27 ~ "EU member state",
                           iso2 %in% rest_of_europe ~ "Rest of Europe",
                           iso2 %in% outside_europe ~ "Outside Europe",
                           TRUE ~ "European microstate or territory"),
         ratio = 100 * safari / ios) %>%
  select(iso2, name, group, month, date, safari, ios, ratio, google) %>%
  arrange(iso2, date)
write_csv(country_month, "data/processed/country_month.csv")

# Before = Jan 2022 to Feb 2024, after = Apr 2024 to Aug 2026; March 2024 is left out
country_month %>%
  mutate(period = case_when(date < ym("2024-03") ~ "before",
                            date > ym("2024-03") ~ "after")) %>%
  filter(!is.na(period)) %>%
  group_by(iso2, name, group, period) %>%
  summarise(ratio = mean(ratio), google = mean(google), .groups = "drop") %>%
  pivot_wider(names_from = period, values_from = c(ratio, google)) %>%
  transmute(iso2, name, group,
            ratio_before, ratio_after, change = ratio_after - ratio_before,
            google_before, google_after, google_change = google_after - google_before,
            class = case_when(change > 0 ~ "Increased",
                              change > -4 ~ "Fell by less than 4",
                              change > -8 ~ "Fell by 4 to 8",
                              change > -12 ~ "Fell by 8 to 12",
                              TRUE ~ "Fell by 12 or more")) %>%
  write_csv("data/processed/country_change.csv")

# 3. DMA case register -------------------------------------------------------------------
# One row per case; decisions are "dd.mm.yyyy - type" lines
cases <- read_excel("data/raw/dma_cases/export_search-digital-markets-act_2026-05-29_14-40.xlsx") %>%
  transmute(case = `Case number`, title = `Case title`, companies = Companies,
            decisions = Decisions, obligations = Obligations)

# The export names the legal entity. Three cases name none: two Apple cases (named in
# the title) and the cloud investigation, which covers a market, not one company.
company_names <- c("Alphabet Inc." = "Alphabet", "Apple Inc." = "Apple",
                   "Apple Distribution International Limited" = "Apple",
                   "MICROSOFT CORPORATION" = "Microsoft", "Meta Platforms, Inc." = "Meta",
                   "Amazon.com Inc." = "Amazon", "Amazon.com, Inc." = "Amazon",
                   "Booking Holdings Inc" = "Booking", "ByteDance Ltd." = "ByteDance",
                   "Bytedance Ltd" = "ByteDance", "X Holdings Corp." = "X",
                   "Samsung Electronics Co., Ltd" = "Samsung")
cases <- cases %>%
  mutate(company = unname(company_names[str_trim(str_extract(companies, "^[^\n]+"))]),
         company = case_when(!is.na(company) ~ company,
                             str_detect(title, "Apple") ~ "Apple",
                             str_detect(title, "^Cloud") ~ "Cloud services"))

# One row per dated decision, classified by its type
decisions <- cases %>%
  separate_longer_delim(decisions, "\n") %>%
  mutate(parts = str_match(decisions, "^\\s*(\\d{2}\\.\\d{2}\\.\\d{4})\\s*-\\s*(.+?)\\s*$"),
         date = dmy(parts[, 2]), type = parts[, 3]) %>%
  filter(!is.na(date)) %>%
  mutate(stage = case_when(
    str_detect(type, "^Designation decision|^Review of designation") ~ "Designated",
    str_detect(type, "accepting rebuttal") ~ "Rebuttal accepted",
    str_detect(type, "market investigation") ~ "Market investigation",
    str_detect(type, "open proceedings") ~ "Proceedings opened",
    str_detect(type, "^Preliminary findings") ~ "Preliminary findings",
    str_detect(type, "^Non-compliance decision|^Decision based on Art\\.8$|^Closure decision") ~ "Final decision",
    TRUE ~ "Other procedural decision")) %>%
  select(case, title, company, date, type, stage) %>%
  arrange(date, company)
write_csv(decisions, "data/processed/dma_decisions.csv")

# The furthest stage each gatekeeper has reached, and when it first got there
gatekeepers <- c("Alphabet", "Amazon", "Apple", "Booking", "ByteDance", "Meta", "Microsoft")
stages <- c("Designated", "Proceedings opened", "Preliminary findings", "Final decision")
decisions %>%
  filter(company %in% gatekeepers, stage %in% stages) %>%
  group_by(company, stage) %>%
  summarise(first_date = min(date), decisions = n(),
            detail = paste(format(date, "%d %b %Y"), type, sep = ": ", collapse = "<br>"),
            .groups = "drop") %>%
  complete(company = gatekeepers, stage = stages, fill = list(decisions = 0)) %>%
  mutate(stage = factor(stage, levels = stages)) %>%
  arrange(company, stage) %>%
  write_csv("data/processed/gatekeeper_stages.csv")

# Cases where the Commission opened proceedings, linked to the index's mechanisms through
# the DMA articles of their EU legal basis (Art. 7 without a paragraph covers all of Art. 7)
articles <- index %>%
  filter(layer == "de_jure", level == "jurisdiction", jurisdiction == "EU") %>%
  separate_longer_delim(instrument_basis, "; ") %>%
  filter(str_detect(instrument_basis, "^DMA Art")) %>%
  transmute(article = str_remove(instrument_basis, "^DMA Art\\. "), mechanism_id) %>%
  distinct()

decisions %>%
  filter(stage == "Proceedings opened") %>%
  distinct(case) %>%
  left_join(select(cases, case, title, company, obligations), by = "case") %>%
  separate_longer_delim(obligations, "\n") %>%
  mutate(article = str_match(obligations, "^Article\\s+([0-9]+(\\([0-9]+\\))?)")[, 2]) %>%
  bind_rows(mutate(., article = str_remove(article, "\\(.*"))) %>%
  inner_join(articles, by = "article", relationship = "many-to-many") %>%
  distinct(case, title, company, mechanism_id) %>%
  write_csv("data/processed/proceedings.csv")
