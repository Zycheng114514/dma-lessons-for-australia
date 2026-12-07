# 02_figures.R
# Builds the eleven ggplot figures from the tables in data/processed. index.qmd makes them
# interactive with ggiraph; slides.qmd prints some of them as static images.
# Source it after R/theme_project.R:  source("R/02_figures.R")

library(tidyverse)
library(ggiraph)
library(geofacet)
library(sf)
library(rnaturalearth)
sf_use_s2(FALSE)  # crop in flat coordinates, not on the sphere

col <- project_colors
font <- project_font()

# Text for tooltips: keep it short and safe inside HTML
shorten <- function(x, n = 320) if_else(str_length(x) > n, paste0(str_sub(x, 1, n), "…"), x)
html <- function(x) str_replace_all(x, c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;", "\n" = "<br>"))
level_name <- function(score) case_when(score == 1 ~ "Full", score == 0.5 ~ "Partial", score == 0 ~ "None")
two <- function(x) sprintf("%.2f", round(x + 1e-9, 2))  # round half up, as the index's documents do

index_scores <- read_csv("data/processed/index_scores.csv", show_col_types = FALSE)
legal_scores <- read_csv("data/processed/legal_scores.csv", show_col_types = FALSE)
market_scores <- read_csv("data/processed/market_scores.csv", show_col_types = FALSE)
country_month <- read_csv("data/processed/country_month.csv", show_col_types = FALSE)
country_change <- read_csv("data/processed/country_change.csv", show_col_types = FALSE)
gatekeeper_stages <- read_csv("data/processed/gatekeeper_stages.csv", show_col_types = FALSE)
proceedings <- read_csv("data/processed/proceedings.csv", show_col_types = FALSE)

dimension_order <- c("User switching", "Rival access", "Neutrality", "Data and interoperability")
mechanism_order <- legal_scores %>% distinct(mechanism_id, mechanism) %>% arrange(mechanism_id) %>% pull(mechanism)

# 1. The law: 16 protections, EU before the DMA and nine jurisdictions in mid-2026 -------------
jurisdiction_index <- index_scores %>%
  filter(layer == "de_jure", level == "jurisdiction") %>%
  arrange(desc(index), place)
columns <- c("Google Search", "Apple App Store", jurisdiction_index$place)
column_labels <- c("Google\nSearch", "Apple\nApp Store",
                   paste0(str_replace(jurisdiction_index$place, " ", "\n"), "\n", two(jurisdiction_index$index)))

law <- legal_scores %>%
  filter(level == "jurisdiction" | period == "baseline") %>%
  mutate(column = factor(place, levels = columns, labels = column_labels),
         group = if_else(level == "market", "EU before the DMA\n(Dec 2023)", "Mid-2026"),
         mechanism = factor(mechanism, levels = rev(mechanism_order)),
         dimension = factor(dimension, levels = dimension_order),
         level = factor(level_name(score), levels = c("None", "Partial", "Full"),
                        labels = names(project_palettes$legal_score)),
         proposal = place == "Australia" & !is.na(pipeline),
         tooltip = paste0("<b>", html(place), " · ", html(mechanism), "</b><br>",
                          level_name(score), " (", score, "): existence ", existence, ", scope ", scope,
                          ", enforceability ", enforceability,
                          if_else(is.na(basis), "", paste0("<br>Legal basis: ", html(basis))),
                          if_else(is.na(pipeline), "", paste0("<br>Not yet law: ", html(pipeline))),
                          "<br><br>", html(shorten(rationale)))) %>%
  filter(!is.na(column))
au_column <- tail(levels(law$column), 1)

fig_law <- ggplot(law, aes(column, mechanism)) +
  geom_tile_interactive(aes(fill = level, tooltip = tooltip, data_id = mechanism),
                        colour = col[["paper"]], linewidth = 0.6) +
  geom_tile(data = filter(law, place == "Australia"), fill = NA, colour = col[["focus"]],
            linewidth = 0.9, width = 0.97, height = 0.97) +
  geom_point(data = filter(law, proposal), aes(shape = "In a bill or proposal, not yet law"),
             size = 1.4, colour = col[["ink"]]) +
  facet_grid(dimension ~ group, scales = "free", space = "free", switch = "y") +
  scale_fill_legal_score(name = NULL, guide = guide_legend(order = 2)) +    # fixed order: the dot's key first
  scale_shape_manual(values = 16, name = NULL, guide = guide_legend(order = 1)) +
  scale_x_discrete(position = "top") +
  labs(title = "The DMA gave the EU all 16 protections at once; Australia has partial cover for 2",
       subtitle = paste0("Legal protection for each mechanism of the Contestability Index. Under each name: the legal index, ",
                         "from 0 to 1. Before the DMA,\ntwo EU markets were scored with the DMA's obligations left out."),
       x = NULL, y = NULL,
       caption = paste0("Score = lowest of existence, scope and enforceability. Australia's bills and proposals: ",
                        "the Digital Competition Regime (Treasury, 2024) and the Unfair Trading Practices Bill 2026.\n",
                        "Source: Contestability Index, legal layer (Cheng, Xu and Yakout), database of 24 September 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(), strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8.5, face = "bold", colour = col[["ink_soft"]]),
        strip.text.x = element_text(size = 9, face = "bold", hjust = 0, colour = col[["ink_soft"]]),
        axis.text.x.top = element_text(size = 8.5, lineheight = 0.95, colour = col[["ink"]], vjust = 0),
        axis.text.y = element_text(size = 9, colour = col[["ink"]]),
        panel.spacing.y = unit(0.3, "lines"), panel.spacing.x = unit(0.8, "lines"))

# 2. The market: 48 indicators in three EU markets, December 2023 and July 2026 -----------------
market_index <- index_scores %>%
  filter(layer == "de_facto") %>%
  select(place, period, index) %>%
  pivot_wider(names_from = period, values_from = index)
market_names <- set_names(paste0(market_index$place, ": ", two(market_index$baseline), " → ",
                                 two(market_index$current)), market_index$place)

market <- market_scores %>%
  mutate(market = factor(market_names[market], levels = market_names[c("Apple App Store", "Google Play", "Google Search")]),
         mechanism = factor(mechanism, levels = rev(mechanism_order)),
         dimension = factor(dimension, levels = dimension_order),
         moved = case_when(status != "scored" ~ "No score", after > before ~ "Moved", TRUE ~ "Did not move"),
         label = case_when(status == "missing" ~ "no evidence", status == "not_applicable" ~ "n/a"),
         tooltip = paste0("<b>", html(str_remove(market, ":.*")), " · ", html(mechanism), "</b><br>",
                          if_else(status == "scored", paste0(before, " in Dec 2023 → ", after, " in Jul 2026"),
                                  str_replace(status, "_", " ")),
                          "<br><br>", html(shorten(evidence, 420))))
scored <- filter(market, status == "scored")

fig_market <- ggplot(market, aes(y = mechanism)) +
  geom_blank() +  # sets the order of the rows before the interactive layers
  geom_vline(xintercept = 1, colour = col[["context_light"]], linewidth = 2.5) +
  geom_segment(data = filter(scored, after > before), aes(x = before, xend = after - 0.06),
               colour = col[["focus"]], linewidth = 0.7,
               arrow = arrow(length = unit(4, "pt"), type = "closed")) +
  geom_point_interactive(data = scored, aes(x = before, tooltip = tooltip, data_id = mechanism),
                         shape = 21, size = 2.2, fill = col[["paper"]], colour = col[["context"]], stroke = 0.9) +
  geom_point_interactive(data = filter(scored, after > before),
                         aes(x = after, tooltip = tooltip, data_id = mechanism),
                         size = 2.4, colour = col[["focus"]]) +
  geom_text(data = filter(market, !is.na(label)), aes(x = 0.5, label = label), size = pt_to_mm(7.5),
            fontface = "italic", colour = col[["context"]], family = font) +
  facet_grid(dimension ~ market, scales = "free_y", space = "free_y", switch = "y") +
  scale_x_continuous(breaks = c(0, 0.5, 1), labels = c("None", "Partial", "Full"),
                     limits = c(-0.12, 1.12)) +
  labs(title = "Market conditions moved about halfway: most indicators went from none to partial",
       subtitle = paste0("Market (de facto) score of each indicator in three EU gatekeeper markets. Gray circle: December 2023; ",
                         "blue: July 2026, where it moved.\nAfter each market: its index, December 2023 → July 2026. ",
                         "The gray band at Full is what the law has required since 2024."),
       x = NULL, y = NULL,
       caption = paste0("Index = mean of four dimensions, each the mean of its scored indicators. ",
                        "Source: Contestability Index, market layer (Cheng, Xu and Yakout), database of 24 September 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_line(colour = col[["grid"]], linewidth = 0.25),
        panel.grid.major.x = element_line(colour = col[["grid"]], linewidth = 0.35),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8.5, face = "bold", colour = col[["ink_soft"]]),
        strip.text.x = element_text(size = 10, face = "bold", hjust = 0),
        axis.text.y = element_text(size = 9, colour = col[["ink"]]),
        panel.spacing.y = unit(0.3, "lines"), panel.spacing.x = unit(1.2, "lines"))

# 3. The users: every European country's line, placed on a grid shaped like Europe ------------
# Grid positions from geofacet's europe_countries_grid1, plus Kosovo, the South Caucasus and a
# key panel for the EU-27 average. Drawn with facet_grid(row ~ col); empty cells stay blank.
europe_grid <- as_tibble(unclass(geofacet::europe_countries_grid1)) %>%
  select(row, col, iso2 = code) %>%
  bind_rows(tibble(row = c(8, 6, 7, 7, 1), col = c(6, 10, 10, 11, 10),
                   iso2 = c("XK", "GE", "AM", "AZ", "EU27")))
short_names <- c("United Kingdom" = "UK", "Bosnia and Herz." = "Bosnia", "North Macedonia" = "N. Maced.",
                 "Luxembourg" = "Luxemb.", "Netherlands" = "Netherl.", "Montenegro" = "Monten.",
                 "Azerbaijan" = "Azerb.", "Switzerland" = "Switzerl.", "EU-27" = "EU-27 avg.")

europe <- country_month %>%
  inner_join(europe_grid, by = "iso2") %>%
  left_join(select(country_change, iso2, change, ratio_before, ratio_after), by = "iso2") %>%
  mutate(role = case_when(iso2 == "EU27" ~ "average", group == "EU member state" ~ "focus", TRUE ~ "context"),
         tooltip = sprintf("<b>%s</b> (%s)<br>Average before: %.1f<br>Average after: %.1f<br>Change: %.1f points",
                           name, if_else(role == "context", "not in the EU", "EU"), ratio_before, ratio_after, change))
panels <- europe %>%
  distinct(iso2, name, row, col, role, change) %>%
  mutate(label = sprintf("%s %+.1f", recode(name, !!!short_names), change))
key <- filter(panels, iso2 == "EU27")
key_labels <- bind_rows(
  tibble(date = as.Date("2021-10-01"), ratio = c(100, 60), label = c("100", "60"), hjust = 1, vjust = 0.5),
  tibble(date = as.Date(c("2022-01-01", "2026-01-01")), ratio = 34, label = c("2022", "2026"), hjust = 0.5, vjust = 1)) %>%
  crossing(select(key, row, col))

fig_europe <- ggplot(europe, aes(date, ratio)) +
  geom_hline(data = crossing(panels, y = c(60, 80, 100)), aes(yintercept = y),
             colour = col[["grid"]], linewidth = 0.25) +
  geom_vline(data = panels, aes(xintercept = policy_date), linetype = "22", linewidth = 0.3,
             colour = col[["reference"]]) +
  geom_line_interactive(aes(colour = role, linewidth = role, tooltip = tooltip, data_id = iso2)) +
  geom_text(data = panels, aes(x = as.Date("2021-12-01"), y = 104, label = label,
                               fontface = if_else(role == "average", "bold", "plain")),
            hjust = 0, vjust = 0, size = pt_to_mm(7.5), colour = col[["ink"]], family = font) +
  geom_text(data = key_labels, aes(label = label, hjust = hjust, vjust = vjust),
            size = pt_to_mm(6.5), colour = col[["ink_soft"]], family = font) +
  facet_grid(row ~ col) +
  scale_colour_manual(values = c(focus = col[["focus"]], context = col[["context"]], average = col[["focus"]]),
                      guide = "none") +
  scale_linewidth_manual(values = c(focus = 0.55, context = 0.55, average = 1.1), guide = "none") +
  coord_cartesian(ylim = c(40, 114), clip = "off") +
  labs(title = "Safari's relative use fell across Europe, inside and outside the EU",
       subtitle = paste0("100 × Safari's share ÷ iOS's share of mobile page views, monthly, Jan 2022 to Aug 2026, ",
                         "each country placed roughly where it is.\nBlue: EU member states, which got Apple's browser ",
                         "choice screen in March 2024 (dashed line). After each name: change in the average."),
       x = NULL, y = NULL,
       caption = paste("Change: average of Apr 2024 to Aug 2026 minus Jan 2022 to Feb 2024, in ratio points.",
                       "Grid adapted from geofacet's europe_countries_grid1.\nSource: Statcounter Global Stats; Eurostat.",
                       project_notes[["page_views"]])) +
  theme_project() +
  theme(strip.text = element_blank(), axis.text = element_blank(), panel.grid = element_blank(),
        panel.spacing.x = unit(0.45, "lines"), panel.spacing.y = unit(0.9, "lines"))

# 4. Search: change in Google's share of search, EU and eight countries outside it -------------
outside_names <- c(CH = "Switzerland", NO = "Norway", CA = "Canada", AU = "Australia", JP = "Japan",
                   US = "United States", GB = "United Kingdom", KR = "South Korea")
search <- country_change %>%
  filter(!is.na(google_change)) %>%
  mutate(group = if_else(group == "Outside Europe" | iso2 %in% c("CH", "NO", "GB"), "Outside the EU", "In the EU"),
         row = case_when(iso2 == "EU27" ~ "EU-27, weighted average",
                         group == "In the EU" ~ "Member states",
                         TRUE ~ outside_names[iso2]),
         row = fct_reorder(row, google_change, .desc = TRUE),
         row = fct_relevel(row, "Member states", "EU-27, weighted average", after = Inf),
         role = if_else(group == "In the EU", "focus", "context"),
         label = if_else(row == "Member states", NA, sprintf("%.1f", google_change)),
         tooltip = sprintf("<b>%s</b><br>Google's share before: %.1f%%<br>after: %.1f%%<br>Change: %.1f points",
                           name, google_before, google_after, google_change))
search_ends <- search %>%
  filter(row == "Member states") %>%
  slice(which.min(google_change), which.max(google_change)) %>%
  mutate(label = sprintf("%s %.1f", name, google_change))

fig_search <- ggplot(search, aes(google_change, row)) +
  geom_vline(xintercept = 0, colour = col[["context"]], linewidth = 0.4) +
  geom_point_interactive(data = filter(search, row == "Member states"),
                         aes(tooltip = tooltip, data_id = iso2), shape = "|", size = 5, colour = col[["focus"]]) +
  geom_point_interactive(data = filter(search, row != "Member states"),
                         aes(colour = role, tooltip = tooltip, data_id = iso2), size = 3.2) +
  geom_text(aes(label = label, colour = role), nudge_y = 0.38, size = pt_to_mm(project_type$label),
            fontface = "bold", na.rm = TRUE, family = font) +
  geom_text(data = search_ends, aes(label = label), nudge_y = -0.42, size = pt_to_mm(project_type$annotation),
            colour = col[["ink_soft"]], family = font) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  scale_colour_focus() +
  scale_x_continuous(limits = c(-20, 0.5), breaks = seq(-20, 0, 5)) +
  labs(title = "Google's share of search fell no more in the EU than outside it",
       subtitle = paste0("Change in Google's share of search page views (all devices), Jan 2022 to Feb 2024 vs Apr 2024 to Aug 2026, ",
                         "percentage points.\nEach tick is one EU member state."),
       x = "Change in percentage points", y = NULL,
       caption = paste("From March 2024 the DMA required a search-engine choice screen on Android and in Chrome.",
                       "Source: Statcounter Global Stats; Eurostat.", project_notes[["eu_weights"]], sep = "\n")) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = col[["grid"]], linewidth = 0.35),
        axis.text.y = element_text(size = 10, colour = col[["ink"]]),
        strip.text.y = element_text(angle = 0, hjust = 0, size = 10, face = "bold"))

# 5. Enforcement: how far each gatekeeper's formal proceedings have gone ------------------------
stage_levels <- c("Designated", "Proceedings opened", "Preliminary findings", "Final decision")
furthest <- gatekeeper_stages %>%
  filter(!is.na(first_date)) %>%
  mutate(step = match(stage, stage_levels)) %>%
  group_by(company) %>%
  slice_max(step, n = 1) %>%
  ungroup() %>%
  select(company, last_step = step, last_date = first_date)
company_order <- furthest %>% arrange(desc(last_step), last_date, company) %>% pull(company)

stages <- gatekeeper_stages %>%
  left_join(furthest, by = "company") %>%
  mutate(step = match(stage, stage_levels),
         company = factor(company, levels = rev(company_order)),
         stage = factor(stage, levels = stage_levels),
         state = case_when(!is.na(first_date) ~ "Reached",
                           step < last_step ~ "Passed, not in the register",
                           TRUE ~ "Not reached"),
         colour = if_else(state == "Not reached", "Not reached", as.character(stage)),
         tooltip = case_when(state == "Reached" ~ paste0("<b>", company, " · ", stage, "</b><br>", detail),
                             state == "Passed, not in the register" ~
                               paste0("<b>", company, " · ", stage, "</b><br>The register lists no decision for this step."),
                             TRUE ~ paste0("<b>", company, "</b>: not reached")))
date_labels <- stages %>%
  filter(step == last_step) %>%
  mutate(label = format(last_date, "%e %b %Y") %>% str_trim())

fig_stages <- ggplot(stages, aes(step, company)) +
  geom_segment(data = distinct(stages, company, last_step), aes(x = 1, xend = last_step, y = company, yend = company),
               colour = col[["context"]], linewidth = 1.2) +
  geom_point_interactive(aes(tooltip = tooltip, data_id = company, colour = colour, shape = state, size = state),
                         stroke = 1) +
  geom_text(data = date_labels, aes(label = label), nudge_y = 0.42, size = pt_to_mm(project_type$label),
            fontface = "bold", colour = col[["ink"]], family = font) +
  annotate("text", x = 4.22, y = 6.5, label = "12 to 13 months after\nthe obligations applied", hjust = 0,
           vjust = 0.5, size = pt_to_mm(project_type$annotation), fontface = "italic", colour = col[["ink_soft"]],
           lineheight = 0.95, family = font) +
  scale_x_continuous(breaks = 1:4, labels = c("Designated", "Proceedings\nopened", "Preliminary\nfindings",
                                              "Final\ndecision"),
                     position = "top", expand = expansion(add = c(0.4, 1.1))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.2))) +
  scale_colour_manual(values = c("Designated" = col[["context"]], "Proceedings opened" = "#A98ACF",
                                 "Preliminary findings" = "#6E48A5", "Final decision" = "#3A1B66",
                                 "Not reached" = col[["context_light"]]), guide = "none") +
  scale_shape_manual(values = c("Reached" = 16, "Passed, not in the register" = 1, "Not reached" = 1), guide = "none") +
  scale_size_manual(values = c("Reached" = 5, "Passed, not in the register" = 3.6, "Not reached" = 2.2), guide = "none") +
  labs(title = "Only Apple and Meta had final DMA compliance decisions by April 2026",
       subtitle = paste0("Furthest stage reached in formal DMA proceedings by each of the seven gatekeepers, ",
                         "with the date it was first reached.\nHollow purple: a step the register does not list, ",
                         "although a later one was reached. Hollow gray: not reached."),
       x = NULL, y = NULL,
       caption = paste0("Final decision: a non-compliance, specification or closure decision. The obligations ",
                        "applied from 7 March 2024 (Booking: designated May 2024).\n",
                        "Source: European Commission, Digital Markets Act case register, exported 29 May 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.x.top = element_text(size = 10, face = "bold", colour = col[["ink"]], lineheight = 0.95),
        axis.text.y = element_text(size = 11, colour = col[["ink"]]))

# 6. Australia: what each protection did in the EU, next to Australia's position ---------------
change_text <- function(before, after, status) {
  case_when(status == "missing" ~ "?", status == "not_applicable" ~ "n/a",
            after > before ~ paste0("+", after - before), TRUE ~ "0")
}
au <- legal_scores %>%
  filter(place == "Australia") %>%
  transmute(mechanism, mechanism_id, dimension, au_score = score,
            proposal = case_when(str_detect(pipeline, "Digital Competition Regime") ~ "Regime",
                                 str_detect(pipeline, "Unfair Trading") ~ "Bill",
                                 TRUE ~ "—"),
            au_tooltip = paste0("<b>Australia · ", html(mechanism), "</b><br>", level_name(score), " (", score, ")",
                                if_else(is.na(pipeline), "<br>No bill or proposal covers it.",
                                        paste0("<br>Not yet law: ", html(pipeline)))))
eu_market <- market_scores %>%
  transmute(mechanism, column = market, value = change_text(before, after, status),
            tooltip = paste0("<b>", market, " · ", html(mechanism), "</b><br>",
                             if_else(status == "scored", paste0(before, " → ", after), str_replace(status, "_", " ")),
                             "<br><br>", html(shorten(evidence, 300))))
eu_cases <- proceedings %>%
  group_by(mechanism_id) %>%
  summarise(cases = n(), titles = paste(html(title), collapse = "<br>"))

table_columns <- c("Australia\ntoday", "In a bill or\nproposal", "Apple\nApp Store", "Google\nPlay",
                   "Google\nSearch", "EU formal\nproceedings")
scorecard <- bind_rows(
  au %>% transmute(mechanism, column = "Australia\ntoday", value = level_name(au_score), tooltip = au_tooltip),
  au %>% transmute(mechanism, column = "In a bill or\nproposal", value = proposal, tooltip = au_tooltip),
  eu_market %>% mutate(column = recode(column, "Apple App Store" = "Apple\nApp Store", "Google Play" = "Google\nPlay",
                                       "Google Search" = "Google\nSearch")),
  au %>%
    left_join(eu_cases, by = "mechanism_id") %>%
    transmute(mechanism, column = "EU formal\nproceedings", value = as.character(replace_na(cases, 0)),
              tooltip = if_else(is.na(cases), "No case with formal proceedings.",
                                paste0("<b>", html(mechanism), "</b>: ", cases, " case(s)<br>", titles)))) %>%
  left_join(distinct(au, mechanism, dimension), by = "mechanism") %>%
  mutate(column = factor(column, levels = table_columns),
         mechanism = factor(mechanism, levels = rev(mechanism_order)),
         dimension = factor(dimension, levels = dimension_order),
         part = case_when(column %in% table_columns[1:2] ~ "Australia",
                          column == table_columns[6] ~ "EU enforcement",
                          TRUE ~ "EU market change, 2023 to 2026"),
         part = factor(part, levels = c("Australia", "EU market change, 2023 to 2026", "EU enforcement")),
         fill = case_when(column == "Australia\ntoday" ~ value,
                          value %in% c("+0.5", "+1") ~ value,
                          column == "EU formal\nproceedings" & value %in% c("3", "4", "5", "6") ~ "Most cases",
                          TRUE ~ "Plain"),
         bold = fill != "Plain")

fig_scorecard <- ggplot(scorecard, aes(column, mechanism)) +
  geom_tile_interactive(aes(fill = fill, tooltip = tooltip, data_id = mechanism),
                        colour = col[["paper"]], linewidth = 0.8) +
  geom_text(aes(label = value, fontface = if_else(bold, "bold", "plain"),
                colour = if_else(fill %in% c("Full", "+1", "Most cases"), "light", "dark")),
            size = pt_to_mm(8.5), family = font) +
  facet_grid(dimension ~ part, scales = "free", space = "free", switch = "y") +
  scale_fill_manual(values = c("None" = "#EAF4F1", "Partial" = "#6FB7A5", "Full" = "#16695A",
                               "+0.5" = "#C9C2E0", "+1" = project_palettes$difference[["increase"]],
                               "Most cases" = col[["focus"]], "Plain" = "#F6F7F8"), guide = "none") +
  scale_colour_manual(values = c(light = col[["paper"]], dark = col[["ink"]]), guide = "none") +
  scale_x_discrete(position = "top") +
  labs(title = "EU markets moved only partly; two protections drew most enforcement",
       subtitle = paste0("For each protection: Australia's legal score and whether a bill or proposal covers it, the change\n",
                         "in each EU market's score from 2023 to 2026, and the Commission's cases with formal proceedings.\n",
                         "?: no evidence. n/a: does not apply to that market."),
       x = NULL, y = NULL,
       caption = paste0("Regime: Australia's proposed Digital Competition Regime. Bill: Unfair Trading Practices Bill 2026. ",
                        "Sources: Contestability Index (Cheng, Xu and Yakout);\nEuropean Commission DMA case register, ",
                        "exported 29 May 2026.")) +
  theme_project() +
  theme(panel.grid.major = element_blank(), strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8.5, face = "bold", colour = col[["ink_soft"]]),
        strip.text.x = element_text(size = 9, face = "bold", hjust = 0, colour = col[["ink_soft"]]),
        axis.text.x.top = element_text(size = 8.5, lineheight = 0.95, colour = col[["ink"]], vjust = 0),
        axis.text.y = element_text(size = 9, colour = col[["ink"]]),
        panel.spacing.x = unit(0.8, "lines"), panel.spacing.y = unit(0.3, "lines"))

# 7. Law and market side by side: the index of three EU markets, before and after -------------
panel_names <- c(de_jure = "What the law requires (de jure)", de_facto = "What the market shows (de facto)")
slope <- index_scores %>%
  filter(level == "market") %>%
  mutate(date = if_else(period == "baseline", as.Date("2023-12-01"), ym(observed)),
         panel = factor(panel_names[layer], levels = panel_names),
         tooltip = sprintf("<b>%s</b>, %s<br>%s index: %s", place, format(date, "%b %Y"),
                           if_else(layer == "de_jure", "Legal", "Market"), two(index)))
# labels at the start of each line; a few are moved so they do not overlap
slope_start <- slope %>%
  filter(period == "baseline") %>%
  mutate(y = index + case_when(place == "Apple App Store" & layer == "de_facto" ~ -0.02,
                               place == "Google Play" ~ 0.02,
                               place == "Apple App Store" ~ -0.015,
                               place == "Google Search" & layer == "de_jure" ~ 0.015,
                               TRUE ~ 0),
         label = case_when(layer == "de_facto" ~ two(index),
                           place == "Google Search" ~ paste("Search", two(index)),
                           TRUE ~ paste("App Store", two(index))))
market_now <- slope %>% filter(layer == "de_facto", period == "current")
slope_end <- tibble(layer = c("de_jure", "de_facto", "de_facto", "de_facto"),
                    y = c(1.00, 0.565, 0.505, 0.445),
                    label = c("1.00 in all three markets",
                              paste("Apple App Store", two(market_now$index[market_now$place == "Apple App Store"])),
                              paste("Google Search", two(market_now$index[market_now$place == "Google Search"])),
                              paste("Google Play", two(market_now$index[market_now$place == "Google Play"])))) %>%
  mutate(panel = factor(panel_names[layer], levels = panel_names))

fig_slope <- ggplot(slope, aes(date, index, group = place)) +
  geom_line(aes(colour = layer), linewidth = 1.1) +
  geom_point_interactive(aes(colour = layer, tooltip = tooltip, data_id = place), size = 2.6) +
  geom_text(data = slope_start, aes(y = y, label = label, colour = layer), hjust = 1, nudge_x = -25,
            size = pt_to_mm(project_type$label), fontface = "bold", family = font) +
  geom_text(data = slope_end, aes(x = as.Date("2026-07-01"), y = y, label = label, colour = layer),
            inherit.aes = FALSE, hjust = 0, nudge_x = 25, size = pt_to_mm(project_type$label),
            fontface = "bold", family = font) +
  facet_wrap(~ panel) +
  scale_colour_manual(values = c(de_jure = col[["context"]], de_facto = col[["focus"]]), guide = "none") +
  scale_x_date(breaks = as.Date(c("2023-12-01", "2026-07-01")), labels = c("Dec 2023", "Mid-2026"),
               expand = expansion(mult = c(0.7, 0.9))) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, 0.25)) +
  labs(title = "The law moved all the way; market conditions moved about halfway",
       subtitle = paste0("Contestability Index for three EU gatekeeper markets, from 0 (not contestable) to 1 (fully contestable),\n",
                         "before the DMA's obligations applied and in mid-2026"),
       x = NULL, y = NULL,
       caption = paste0("Market conditions score what can be observed, such as whether a choice screen is shown or rival app stores operate. ",
                        "Google Play's 2023 legal score was not coded.\n",
                        "Source: Contestability Index, legal and market layers (Cheng, Xu and Yakout), database of 24 September 2026.")) +
  theme_project() +
  theme(strip.text = element_text(size = 11, face = "bold", hjust = 0))

# 8. Safari over time: the EU-27 and the five countries of Exercise 1 ------------------------
places <- c(EU27 = "EU-27 (weighted average)", US = "United States", GB = "United Kingdom",
            CH = "Switzerland", AU = "Australia", JP = "Japan")
six <- country_month %>%
  filter(iso2 %in% names(places)) %>%
  left_join(select(country_change, iso2, change), by = "iso2") %>%
  mutate(panel = sprintf("%s: %.1f", places[iso2], change),
         panel = fct_reorder(panel, match(iso2, names(places))),
         role = if_else(iso2 == "EU27", "focus", "context"),
         tooltip = sprintf("<b>%s</b>, %s: %.1f", places[iso2], format(date, "%b %Y"), ratio))
six_end <- filter(six, month == "2026-08")
rule_labels <- six %>%
  distinct(iso2, panel) %>%
  mutate(label = if_else(iso2 == "EU27", "DMA obligations\napply, Mar 2024", "EU date"))
japan_screen <- six %>%
  distinct(iso2, panel) %>%
  filter(iso2 == "JP") %>%
  mutate(date = as.Date("2025-12-15"), label = "Japan's own\nscreen")
# One-month drops in the United States and Australia, as the Exercise 1 feedback asked
dips <- six %>%
  filter(iso2 %in% c("US", "AU")) %>%
  group_by(iso2) %>%
  slice_min(ratio, n = 1) %>%
  ungroup() %>%
  mutate(label = paste0(format(date, "%b %Y"), ": one-month\ndrop to ", sprintf("%.1f", ratio)))

fig_safari <- ggplot(six, aes(date, ratio)) +
  policy_rule() +
  policy_label(data = rule_labels, y = 100) +
  geom_vline(data = japan_screen, aes(xintercept = date), linetype = "22", linewidth = 0.45,
             colour = col[["reference"]]) +
  geom_text(data = japan_screen, aes(date, 64, label = label), hjust = 1.05, lineheight = 0.95,
            size = pt_to_mm(project_type$annotation), fontface = "italic", colour = col[["ink_soft"]], family = font) +
  geom_line(aes(colour = role), linewidth = 0.9) +
  geom_point_interactive(aes(colour = role, tooltip = tooltip, data_id = iso2), size = 0.6, alpha = 0.01) +
  geom_point(data = six_end, aes(colour = role), size = 1.9) +
  geom_text(data = six_end, aes(label = sprintf("%.1f", ratio), colour = paste0(role, "_text")),
            nudge_x = 40, hjust = 0, fontface = "bold", size = pt_to_mm(project_type$label), family = font) +
  geom_text(data = dips, aes(label = label), nudge_x = -45, hjust = 1, vjust = 0.6, lineheight = 0.95,
            size = pt_to_mm(project_type$annotation), fontface = "italic", colour = col[["ink_soft"]], family = font) +
  facet_wrap(~ panel, ncol = 3) +
  scale_colour_manual(values = c(focus = col[["focus"]], context = col[["context"]],
                                 focus_text = col[["focus"]], context_text = col[["ink_soft"]]), guide = "none") +
  scale_x_date(breaks = as.Date(paste0(2022:2026, "-01-01")), date_labels = "%Y",
               expand = expansion(mult = c(0.02, 0.01))) +
  scale_y_continuous(breaks = seq(60, 100, 10)) +
  coord_cartesian(xlim = as.Date(c("2022-01-01", "2027-03-01")), ylim = c(60, 100)) +
  labs(title = "Safari's relative use fell in the EU and elsewhere",
       subtitle = paste0("100 × Safari's share ÷ iOS's share of mobile page views, monthly. After each name: change in the average,\n",
                         "Jan 2022 to Feb 2024 vs Apr 2024 to Aug 2026, in ratio points. Labels: August 2026."),
       x = NULL, y = NULL,
       caption = paste("Source: Statcounter Global Stats; Eurostat.", project_notes[["page_views"]],
                       project_notes[["eu_weights"]], sep = "\n")) +
  theme_project()

# 9. The map: change in the Safari ratio by country, EU border outlined -------------------------
pal <- project_palettes$difference
oranges <- colorRampPalette(c(pal[["none"]], pal[["decrease"]]), space = "Lab")(5)
class_colours <- c("Fell by 12 or more" = oranges[5], "Fell by 8 to 12" = oranges[4],
                   "Fell by 4 to 8" = oranges[3], "Fell by less than 4" = oranges[2],
                   "Increased" = pal[["increase"]], "No data" = col[["missing"]])
eu_codes <- country_change %>% filter(group == "EU member state") %>% pull(iso2)

# Countries in the EU's equal-area projection (EPSG:3035), cut to Europe.
# iso_a2_eh because iso_a2 is -99 for France and Norway.
world <- ne_countries(scale = 50, returnclass = "sf") %>%
  select(iso2 = iso_a2_eh, admin) %>%
  st_crop(c(xmin = -45, xmax = 75, ymin = 20, ymax = 80)) %>%
  st_transform(3035) %>%
  st_crop(c(xmin = 1.75e6, xmax = 7.35e6, ymin = 1.35e6, ymax = 5.45e6)) %>%
  left_join(select(country_change, iso2, name, change, ratio_before, ratio_after, class), by = "iso2") %>%
  mutate(class = if_else(admin == "Northern Cyprus", "No data", class),  # not in Statcounter
         tooltip = if_else(is.na(change), paste0("<b>", admin, "</b><br>No data"),
                           sprintf("<b>%s</b><br>Average before: %.1f<br>Average after: %.1f<br>Change: %.1f points",
                                   name, ratio_before, ratio_after, change)))
europe_sf <- filter(world, !is.na(class))
other_land <- filter(world, is.na(class))
eu_border <- world %>% filter(iso2 %in% eu_codes) %>% summarise(key = "EU member state")

# Labels for countries over 20,000 km2. dx, dy (metres) move a few off borders.
nudges <- tribble(
  ~iso2, ~dx,     ~dy,
  "NO",  -1.0e5,  -3.5e5,
  "SE",   0,      -1.5e5,
  "FI",   0,      -1.0e5,
  "HR",   1.4e5,   1.0e5,
  "NL",   0.6e5,   0,
  "MD",   0.45e5,  0.25e5,
  "GB",   0.3e5,  -0.6e5,
  "RU",  -2.5e5,  -6.0e5,
  "GR",  -0.3e5,   0.3e5,
  "DK",   0.45e5, -0.15e5
)
map_labels <- europe_sf %>%
  filter(!is.na(change), as.numeric(st_area(geometry)) > 2e10) %>%
  left_join(nudges, by = "iso2") %>%
  mutate(dx = replace_na(dx, 0), dy = replace_na(dy, 0), label = sprintf("%.1f", change),
         dark = class %in% c("Fell by 12 or more", "Fell by 8 to 12"))
change_of_code <- function(code) sprintf("%.1f", country_change$change[country_change$iso2 == code])

fig_map <- ggplot() +
  geom_sf(data = other_land, fill = col[["grid"]], colour = col[["paper"]], linewidth = 0.15) +
  geom_sf_interactive(data = europe_sf, aes(fill = class, tooltip = tooltip, data_id = iso2),
                      colour = col[["paper"]], linewidth = 0.2) +
  geom_sf(data = eu_border, aes(colour = key), fill = NA, linewidth = 0.55) +
  # labels sit on a box in the country's colour; white text on the two darkest classes
  geom_sf_label(data = filter(map_labels, !dark), aes(label = label, fill = class, nudge_x = dx, nudge_y = dy),
                size = pt_to_mm(7.5), colour = col[["ink"]], family = font, border.colour = NA,
                label.padding = unit(0.08, "lines"), label.r = unit(0, "pt"), show.legend = FALSE) +
  geom_sf_label(data = filter(map_labels, dark), aes(label = label, fill = class, nudge_x = dx, nudge_y = dy),
                size = pt_to_mm(7.5), colour = col[["paper"]], family = font, border.colour = NA,
                label.padding = unit(0.08, "lines"), label.r = unit(0, "pt"), show.legend = FALSE) +
  scale_fill_manual(values = class_colours, limits = names(class_colours), name = "Change in ratio points") +
  scale_colour_manual(values = c("EU member state" = col[["focus"]]), name = NULL) +
  coord_sf(crs = 3035, xlim = c(1.75e6, 7.35e6), ylim = c(1.35e6, 5.45e6), expand = FALSE, datum = NA) +
  guides(fill = guide_legend(order = 1, ncol = 1),
         colour = guide_legend(order = 2, override.aes = list(fill = col[["paper"]]))) +
  labs(title = "Safari's relative use fell on both sides of the EU's border",
       subtitle = paste0("Change in 100 × Safari's share ÷ iOS's share of mobile page views, Jan 2022 to Feb 2024\n",
                         "vs Apr 2024 to Aug 2026. EU-27 as a whole: ", change_of_code("EU27"),
                         "; Australia: ", change_of_code("AU"), "."),
       x = NULL, y = NULL,
       caption = paste0("Source: Statcounter Global Stats; Eurostat; Natural Earth (1:50m), equal-area projection (EPSG:3035).\n",
                        "March 2024 left out. Kosovo's data start in June 2022. Gray land: outside the comparison.")) +
  theme_project() +
  theme(panel.grid.major = element_blank(), axis.text = element_blank(),
        legend.position = "right", legend.justification = "top",
        panel.border = element_rect(colour = col[["grid"]], fill = NA, linewidth = 0.4))

# 10. Every DMA decision over time (Exercise 2, revised after its feedback) ----------------------
# Designation decisions become one strip; compliance stages get larger marks, and a final
# decision its own shape, so Apple and Meta's final decisions stand out from Alphabet's findings.
stage_labels <- c("Designated" = "Designation decision or review",
                  "Rebuttal accepted" = "Rebuttal accepted (not designated)",
                  "Market investigation" = "Market investigation opened")
decisions <- read_csv("data/processed/dma_decisions.csv", show_col_types = FALSE) %>%
  mutate(stage = recode(stage, !!!stage_labels),
         track = if_else(stage %in% names(project_shapes), "Designation: who is covered (all companies)",
                         "Compliance: is a gatekeeper meeting its obligations?"),
         track = fct_relevel(track, "Designation: who is covered (all companies)"))
timeline <- decisions %>%
  mutate(row = if_else(str_starts(track, "Designation"), "All companies", company)) %>%
  group_by(track, row, date, stage) %>%
  summarise(n = n(), detail = paste(unique(paste0(company, ": ", type)), collapse = "<br>"), .groups = "drop") %>%
  mutate(row = factor(row, levels = c("Alphabet", "Meta", "Apple", "All companies")),
         y = as.numeric(row) + case_when(stage == "Designation decision or review" ~ 0.18,
                                         stage == "Market investigation opened" ~ -0.18,
                                         stage == "Final decision" ~ -0.12,
                                         stage == "Preliminary findings" ~ 0.06,
                                         stage == "Other procedural decision" ~ -0.24,
                                         TRUE ~ 0.18 * (stage == "Proceedings opened")),
         label = if_else(n > 1, as.character(n), ""),
         tooltip = paste0("<b>", format(date, "%d %b %Y"), " · ", stage, "</b><br>", detail))
designation_marks <- timeline %>% filter(str_starts(track, "Designation")) %>%
  mutate(stage = factor(stage, levels = names(project_shapes)))
compliance_marks <- timeline %>% filter(str_starts(track, "Compliance")) %>%
  mutate(stage = factor(stage, levels = names(project_palettes$enforcement_stage)))
timeline_rules <- tibble(track = factor(levels(decisions$track), levels = levels(decisions$track)),
                         label = "DMA obligations apply, 7 March 2024")

fig_timeline <- ggplot() +
  policy_rule() +
  policy_label(data = timeline_rules, y = Inf) +
  geom_point_interactive(data = designation_marks, aes(date, y, shape = stage, tooltip = tooltip, data_id = date),
                         colour = col[["context"]], size = 2.6, stroke = 0.9) +
  geom_point_interactive(data = compliance_marks,
                         aes(date, y, colour = stage, tooltip = tooltip, data_id = date,
                             size = stage == "Final decision"),
                         shape = if_else(compliance_marks$stage == "Final decision", 18,
                                         if_else(compliance_marks$stage == "Other procedural decision", 1, 16))) +
  geom_text(data = timeline, aes(date, y, label = label), nudge_x = 20, hjust = 0,
            size = pt_to_mm(8), colour = col[["ink_soft"]], family = font) +
  facet_wrap(~ track, ncol = 1, scales = "free_y", space = "free_y") +
  scale_shape_designation(name = "Designation") +
  scale_colour_stage(name = "Compliance", breaks = names(project_palettes$enforcement_stage)) +
  scale_size_manual(values = c(`FALSE` = 3.8, `TRUE` = 5.6), guide = "none") +
  scale_x_date(breaks = seq(as.Date("2023-09-01"), as.Date("2026-03-01"), by = "6 months"),
               date_labels = "%b %Y", expand = expansion(mult = c(0.02, 0.03))) +
  scale_y_continuous(breaks = 1:4, labels = c("Alphabet", "Meta", "Apple", "All companies"),
                     expand = expansion(add = c(0.45, 0.75))) +
  coord_cartesian(xlim = as.Date(c("2023-08-15", "2026-06-15"))) +
  guides(shape = guide_legend(order = 1, nrow = 1), colour = guide_legend(order = 2, nrow = 1)) +
  labs(title = "Proceedings opened within three weeks; the first final decisions took a year",
       subtitle = "Every formal decision in the European Commission's DMA case register, September 2023 to April 2026",
       x = NULL, y = NULL,
       caption = paste0("Each mark is one or more decisions on the same day; a number gives the count when it is more than one. ",
                        "Diamond: final decision. Hollow: procedural.\n",
                        "Source: European Commission, Digital Markets Act case register, all cases, exported 29 May 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_line(colour = col[["grid"]], linewidth = 0.3),
        legend.position = "bottom", legend.box = "vertical", legend.box.just = "left",
        legend.spacing.y = unit(1, "pt"), legend.margin = margin(0, 0, 0, 0),
        legend.text = element_text(size = 9), legend.title = element_text(size = 9.5))

# 11. Formal proceedings by protection, and whether Australia's proposal covers it ---------------
obligations <- legal_scores %>%
  filter(place == "Australia") %>%
  select(mechanism_id, mechanism, pipeline) %>%
  left_join(count(proceedings, mechanism_id, name = "cases"), by = "mechanism_id") %>%
  left_join(proceedings %>% group_by(mechanism_id) %>%
              summarise(titles = paste(html(title), collapse = "<br>")), by = "mechanism_id") %>%
  mutate(cases = replace_na(cases, 0)) %>%
  arrange(cases, desc(mechanism_id)) %>%
  mutate(mechanism = fct_inorder(mechanism),
         role = if_else(cases >= 3, "focus", "context"),
         tooltip = paste0("<b>", html(as.character(mechanism)), "</b>: ", cases, " case(s)",
                          if_else(is.na(titles), "", paste0("<br>", titles))))

fig_bars <- ggplot(obligations, aes(cases, mechanism)) +
  geom_col_interactive(aes(fill = role, tooltip = tooltip, data_id = mechanism), width = 0.68) +
  geom_text(aes(label = cases, colour = role), hjust = -0.6, size = pt_to_mm(project_type$label),
            fontface = "bold", family = font) +
  geom_point(data = filter(obligations, !is.na(pipeline)), aes(x = -0.45, shape = "In Australia's proposal or a bill"),
             size = 1.8, colour = col[["ink"]]) +
  scale_fill_manual(values = c(focus = col[["focus"]], context = col[["context_light"]]), guide = "none") +
  scale_colour_manual(values = c(focus = col[["focus"]], context = col[["ink_soft"]]), guide = "none") +
  scale_shape_manual(values = 16, name = NULL) +
  scale_x_continuous(limits = c(-0.7, 4.6), breaks = 0:4, expand = expansion(0)) +
  labs(title = "Interoperability and anti-steering drew the most EU proceedings",
       subtitle = paste0("Commission cases with formal proceedings, by the protection at issue, March 2024 to April 2026.\n",
                         "A case can involve several protections."),
       x = "Cases", y = NULL,
       caption = paste0("Cases: the ", n_distinct(proceedings$case), " in which the Commission opened non-compliance or specification proceedings. ",
                        "The DMA articles named in each case\nare linked to the index's mechanisms through their EU legal basis. ",
                        "Sources: European Commission DMA case register, exported 29 May 2026; Contestability Index.")) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = col[["grid"]], linewidth = 0.35),
        axis.text.y = element_text(size = 9.5, colour = col[["ink"]]),
        legend.position = "top")
