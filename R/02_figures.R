# 02_figures.R
# Builds the eleven ggplot figures from the tables in data/processed. index.qmd makes them
# interactive with ggiraph.
# Source it after R/theme_project.R:  source("R/02_figures.R")

library(tidyverse)
library(ggiraph)

col <- project_colors
font <- project_font()

# Text for tooltips: keep it short and safe inside HTML
shorten <- function(x, n = 320) if_else(str_length(x) > n, paste0(str_sub(x, 1, n), "…"), x)
html <- function(x) str_replace_all(x, c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;", "\n" = "<br>"))
level_name <- function(score) case_when(score == 1 ~ "Full", score == 0.5 ~ "Partial", score == 0 ~ "None")
two <- function(x) sprintf("%.2f", round(x + 1e-9, 2))  # round half up, as the index's documents do
# Numbers a reader sees take a true minus sign (−), not a hyphen
num1 <- function(x, format = "%.1f") str_replace(sprintf(format, x), "-", "\u2212")
minus <- function(text) str_replace_all(text, "(?<=[ (])-(?=\\d)", "\u2212")  # in running text; leaves "EU-27" alone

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
  labs(title = "The biggest change was the ability to remove apps on iOS",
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

# 3. Users: the monthly EU–Australia gap and the two six-month comparisons --------------------
# The rollout month is shown on the time axis but is outside both windows.
comparison_months <- country_month %>%
  filter(group == "EU member state" | iso2 %in% c("EU27", "AU")) %>%
  mutate(window = case_when(between(month, "2024-04", "2024-09") ~ "early",
                            between(month, "2026-03", "2026-08") ~ "late"))
# One observation per month for the 27 members, the weighted EU series and Australia.
stopifnot(n_distinct(comparison_months$iso2) == 29,
          !anyDuplicated(comparison_months[c("iso2", "month")]),
          all(table(comparison_months$iso2, comparison_months$month) == 1),
          !anyNA(comparison_months$ratio))

monthly_gap <- comparison_months %>%
  filter(iso2 %in% c("EU27", "AU")) %>%
  select(date, month, window, iso2, ratio) %>%
  pivot_wider(names_from = iso2, values_from = ratio) %>%
  arrange(date) %>%
  mutate(gap = EU27 - AU,
         tooltip = paste0("<b>", format(date, "%B %Y"), "</b><br>EU-27: ", num1(EU27),
                          "<br>Australia: ", num1(AU), "<br>Difference: ", num1(gap, "%+.1f"), " points"))
gap_means <- monthly_gap %>%
  filter(!is.na(window)) %>%
  group_by(window) %>%
  summarise(n = n(), avg = mean(gap), start = min(date), end = max(date), .groups = "drop") %>%
  mutate(mid = start + (end - start) / 2,
         rule = if_else(window == "early", 6.5, -9.1),
         label_y = if_else(window == "early", 8.8, -11.8),
         label = paste0(if_else(window == "early", "Apr–Sep 2024", "Mar–Aug 2026"),
                        "\n", num1(avg, "%+.1f"), " on average"))
stopifnot(nrow(gap_means) == 2, all(gap_means$n == 6))

fig_gap <- ggplot(monthly_gap, aes(date, gap)) +
  geom_col_interactive(aes(fill = gap < 0, tooltip = tooltip, data_id = month), width = 23) +
  scale_fill_manual(values = c("FALSE" = col[["context"]], "TRUE" = col[["focus"]]), guide = "none") +
  geom_hline(yintercept = 0, linewidth = 0.45, colour = col[["ink"]]) +
  policy_rule() +
  annotate("text", x = as.Date("2024-02-12"), y = 15.6, hjust = 1,
           label = "DMA obligations apply in the EU\n7 March 2024", family = font,
           colour = col[["ink_soft"]], size = 3.7, lineheight = 1.1) +
  annotate("text", x = as.Date("2025-07-01"), y = 13.7, hjust = 1,
           label = "Australia’s ratio dipped for one month\nin August 2025, widening the gap.",
           colour = col[["ink"]], family = font, size = 3.6, lineheight = 1.12) +
  geom_segment(data = gap_means, aes(x = start, xend = end, y = rule, yend = rule, colour = window),
               linewidth = 0.55, inherit.aes = FALSE) +
  geom_text(data = gap_means, aes(mid, label_y, label = label, colour = window), inherit.aes = FALSE,
            fontface = "bold", family = font, size = 3.7, lineheight = 1.1) +
  scale_colour_manual(values = c(early = col[["ink_soft"]], late = col[["focus"]]), guide = "none") +
  annotate("text", x = as.Date("2022-01-01"), y = c(6, -5), hjust = 0, label = c("EU higher", "EU lower"),
           colour = unname(col[c("ink_soft", "focus")]), family = font, fontface = "bold", size = 3.8) +
  scale_x_date(breaks = ym(paste0(2022:2026, "-01")), date_labels = "%Y",
               limits = ymd(c("2021-11-15", "2026-11-01")), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(-10, 15, 5), labels = ~ ifelse(.x == 0, "0", num1(.x, "%+.0f")),
                     limits = c(-14.5, 18)) +
  labs(title = "The EU’s Safari ratio fell below Australia’s in October 2025",
       subtitle = "Each bar shows the EU-27 ratio minus Australia’s in that month. The EU stayed lower through August 2026.",
       x = NULL, y = NULL,
       caption = paste0("Safari ratio = 100 × Safari’s share of mobile page views ÷ iOS’s share. EU weights reflect population and internet use.\n",
                        "Sources: Statcounter Global Stats and Eurostat. The gap cannot isolate the effect of the choice screen.")) +
  theme_project()

# Each heatmap row has its own baseline. The right margin compares period means, not endpoints.
eu_months <- comparison_months %>% filter(group == "EU member state")
country_windows <- eu_months %>%
  filter(!is.na(window)) %>%
  group_by(iso2, name, window) %>%
  summarise(avg = mean(ratio), .groups = "drop") %>%
  pivot_wider(names_from = window, values_from = avg) %>%
  mutate(delta = late - early) %>%
  arrange(desc(delta))
calendar <- sort(unique(eu_months$date))
eu_tiles <- eu_months %>%
  left_join(country_windows, by = c("iso2", "name")) %>%
  mutate(row = factor(name, levels = rev(country_windows$name)), x = match(date, calendar),
         deviation = ratio - early,
         tooltip = paste0("<b>", name, " · ", format(date, "%b %Y"), "</b><br>Safari ratio: ", num1(ratio),
                          "<br>Change from first six-month average: ", num1(deviation, "%+.1f"),
                          "<br>Apr–Sep 2024 average: ", num1(early), "<br>Mar–Aug 2026 average: ", num1(late),
                          "<br>Change between averages: ", num1(delta, "%+.1f")))
boxes <- gap_means %>%
  transmute(left = match(start, calendar) - 0.5, right = match(end, calendar) + 0.5,
            center = (left + right) / 2, heading = if_else(window == "early", "First 6", "Last 6"))
year_ticks <- which(month(calendar) == 1)
delta_x <- length(calendar) + 2.2
n_eu <- nrow(country_windows)
heat_colours <- project_palettes$difference
fig_heat <- ggplot(eu_tiles, aes(x, row)) +
  geom_tile_interactive(aes(fill = deviation, tooltip = tooltip, data_id = iso2), height = 0.93, width = 0.98) +
  scale_fill_gradient2(low = heat_colours[["decrease"]], mid = heat_colours[["none"]],
                       high = heat_colours[["increase"]], limits = c(-16, 16), oob = scales::squish,
                       breaks = seq(-16, 16, 8), labels = c("≤−16", "−8", "0", "+8", "≥+16"),
                       name = "Change in ratio points",
                       guide = guide_colourbar(barwidth = unit(210, "pt"), barheight = unit(9, "pt"))) +
  geom_vline(xintercept = match(floor_date(policy_date, "month"), calendar),
             linetype = "22", colour = col[["reference"]], linewidth = 0.5) +
  geom_rect(data = boxes, aes(xmin = left, xmax = right), ymin = 0.5, ymax = n_eu + 0.5,
            inherit.aes = FALSE, fill = NA, colour = col[["ink"]], linewidth = 0.6) +
  geom_text(data = distinct(eu_tiles, row, delta), aes(x = delta_x, label = num1(delta, "%+.1f")),
            family = font, colour = col[["ink"]], size = 3.4) +
  annotate("text", x = c(boxes$center, delta_x), y = n_eu + 1.2, label = c(boxes$heading, "Δ"),
           fontface = "bold", size = 3.4, family = font, colour = col[["ink"]]) +
  scale_y_discrete(expand = expansion(add = c(0.55, 1.7))) +
  scale_x_continuous(breaks = year_ticks, labels = year(calendar[year_ticks]),
                     limits = c(0.45, delta_x + 2), expand = c(0, 0)) +
  labs(title = "Only Ireland’s Safari ratio rose between the two six-month periods",
       subtitle = paste0("Each month is compared with that country’s April–September 2024 average. Purple means higher, orange means lower.\n",
                         "The dashed line marks March 2024, when the first DMA obligations took effect."),
       x = NULL, y = NULL,
       caption = paste0("Δ = March–August 2026 average minus April–September 2024 average, in ratio points. The boxes mark these two periods.\n",
                        "Safari ratio = 100 × Safari’s share of mobile page views ÷ iOS’s share. Source: Statcounter Global Stats.")) +
  theme_project() +
  theme(panel.grid = element_blank(), axis.text.y = element_text(size = 9.5, colour = col[["ink"]]),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0, "pt"))

# 4. Search: change in Google's share of search, EU and eight countries outside it -------------
outside_names <- c(CH = "Switzerland", NO = "Norway", CA = "Canada", AU = "Australia", JP = "Japan",
                   US = "United States", GB = "United Kingdom", KR = "South Korea")
search <- country_change %>%
  filter(!is.na(google_change)) %>%
  mutate(group = if_else(group == "Outside Europe" | iso2 %in% c("CH", "NO", "GB"), "Outside the EU", "In the EU"),
         row = case_when(iso2 == "EU27" ~ "EU-27, weighted average",
                         group == "In the EU" ~ "Each member state",
                         TRUE ~ outside_names[iso2]),
         row = fct_reorder(row, google_change, .desc = TRUE),
         row = fct_relevel(row, "Each member state", "EU-27, weighted average", after = Inf),
         role = if_else(group == "In the EU", "focus", "context"),
         label = if_else(row == "Each member state", NA, num1(google_change)),
         tooltip = minus(sprintf("<b>%s</b><br>Google's share before: %.1f%%<br>after: %.1f%%<br>Change: %.1f points",
                                 name, google_before, google_after, google_change)))
# the smallest and largest member-state changes are named under their dots; the largest is
# right-aligned so that its name stays clear of the zero line
search_ends <- search %>%
  filter(row == "Each member state") %>%
  slice(which.min(google_change), which.max(google_change)) %>%
  mutate(label = paste(name, num1(google_change)), hjust = c(0.5, 1), x = google_change + c(0, 0.25))

fig_search <- ggplot(search, aes(google_change, row)) +
  geom_vline(xintercept = 0, colour = col[["context"]], linewidth = 0.4) +
  # one dot per member state, spread up and down a little so that close values stay visible
  geom_point_interactive(data = filter(search, row == "Each member state"),
                         aes(tooltip = tooltip, data_id = iso2), size = 2.3, alpha = 0.6, colour = col[["focus"]],
                         position = position_jitter(width = 0, height = 0.2, seed = 1)) +
  geom_point_interactive(data = filter(search, row != "Each member state"),
                         aes(colour = role, tooltip = tooltip, data_id = iso2), size = 3.2) +
  geom_text(aes(label = label, colour = role), hjust = 1, nudge_x = -0.38, size = pt_to_mm(project_type$label),
            fontface = "bold", na.rm = TRUE, family = font) +
  geom_text(data = search_ends, aes(x = x, label = label, hjust = hjust), nudge_y = -0.42,
            size = pt_to_mm(project_type$annotation), colour = col[["ink_soft"]], family = font) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  scale_colour_focus() +
  scale_x_continuous(limits = c(-21.5, 0.5), breaks = seq(-20, 0, 5), labels = ~ num1(.x, "%.0f")) +
  labs(title = "Google's share of search fell no more in the EU than outside it",
       subtitle = paste0("Change in Google's share of search page views (all devices), Jan 2022 to Feb 2024 vs Apr 2024 to Aug 2026, ",
                         "percentage points.\nEach small dot is one EU member state."),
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
  annotate("text", x = 4.34, y = 6.5, label = "12 to 13 months after\nthe obligations applied", hjust = 0,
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

# 7. Compare the two scores within each market at each observation, on identical scales.
# Reserve the missing legal slot for Google Play so the pair always has the same order.
market_order <- c("Apple App Store", "Google Play", "Google Search")
indices <- index_scores %>%
  filter(level == "market") %>%
  complete(place, period, layer) %>%
  mutate(panel = factor(period, levels = c("baseline", "current"),
                        labels = c("December 2023", "Mid-2026")),
         row = match(place, rev(market_order)) + if_else(layer == "de_jure", 0.16, -0.16),
         measure = if_else(layer == "de_jure", "Legal index", "Market index"),
         tooltip = paste0("<b>", place, "</b><br>", measure, " · ", format(ym(observed), "%B %Y"),
                          "<br>", two(index), " out of 1.00"))
observed_indices <- filter(indices, !is.na(index))

fig_indices <- ggplot(observed_indices, aes(index, row)) +
  geom_col_interactive(aes(fill = measure, tooltip = tooltip, data_id = place),
                       orientation = "y", width = 0.26, position = "identity") +
  geom_text(aes(label = two(index)), nudge_x = 0.025, hjust = 0, family = font,
            size = pt_to_mm(11), colour = col[["ink"]], fontface = "bold") +
  geom_text(data = filter(indices, is.na(index)), x = 0.02, label = "Not scored", hjust = 0,
            family = font, size = pt_to_mm(10), fontface = "italic", colour = col[["ink_soft"]]) +
  facet_wrap(~panel) +
  scale_fill_manual(values = c("Legal index" = col[["context"]], "Market index" = col[["focus"]]),
                    name = NULL) +
  scale_x_continuous(limits = c(0, 1.18), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
  scale_y_continuous(breaks = 1:3, labels = rev(market_order), limits = c(0.5, 3.5), expand = c(0, 0)) +
  labs(title = "Market scores reached about half the legal score in all three EU markets",
       subtitle = "The Contestability Index ranges from 0 (no contestability) to 1 (full contestability).",
       x = NULL, y = NULL,
       caption = paste0("The 2026 scores cover EU law in June and market conditions in July. Google Play had no legal assessment in December 2023.\n",
                        "Source: Contestability Index, legal and market layers (Cheng, Xu and Yakout), 24 September 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = col[["grid"]], linewidth = 0.35),
        axis.text.y = element_text(size = 11, colour = col[["ink"]]),
        strip.text = element_text(size = 12, face = "bold", hjust = 0),
        legend.box.spacing = unit(4, "pt"), legend.margin = margin(0, 0, 5, 0))

# 8. One dot per country. Stack close values without changing their x positions.
# Each row needs about 0.6 ratio points of horizontal space for a dot at this chart size.
stack_dots <- function(x, spacing = 0.60) {
  last_x <- numeric()
  rows <- integer(length(x))
  for (i in order(x)) {
    row <- which(c(x[i] - last_x >= spacing, TRUE))[1]
    rows[i] <- row
    last_x[row] <- x[i]
  }
  rows
}
euro_dots <- country_change %>%
  filter(group %in% c("EU member state", "Rest of Europe")) %>%
  group_by(group) %>%
  mutate(base = if_else(group == "EU member state", 8, 1),
         role = if_else(group == "EU member state", "focus", "context"),
         row = base + stack_dots(change) - 1,
         tooltip = minus(sprintf("<b>%s</b><br>Average before: %.1f<br>Average after: %.1f<br>Change: %.1f points",
                                 name, ratio_before, ratio_after, change))) %>%
  ungroup()
euro_medians <- euro_dots %>%
  group_by(group, base, role) %>%
  summarise(mid = median(change), count = n(), .groups = "drop") %>%
  arrange(base) %>%
  mutate(label = paste0(if_else(role == "focus", "EU members", "Other European\ncountries"), "\n(n = ", count, ")"))

fig_distribution <- ggplot(euro_dots) +
  geom_vline(xintercept = 0, colour = col[["reference"]], linewidth = 0.45) +
  geom_hline(data = euro_medians, aes(yintercept = base - 0.55), colour = col[["grid"]]) +
  geom_segment(data = euro_medians, aes(x = mid, xend = mid, y = base - 0.65, yend = base + 4.7),
               colour = col[["ink"]], linetype = "22", linewidth = 0.5) +
  geom_text(data = euro_medians, aes(x = mid, y = base + 5.35, label = paste("Median", num1(mid))),
            family = font, fontface = "bold", colour = col[["ink"]], size = pt_to_mm(11)) +
  geom_point_interactive(aes(change, row, colour = role, data_id = iso2, tooltip = tooltip), size = 4) +
  geom_text(data = filter(euro_dots, iso2 %in% c("IE", "XK")),
            aes(change, row + 1.45, label = paste0(name, "\n", num1(change, "%+.1f"))),
            family = font, colour = col[["ink"]], size = pt_to_mm(10), lineheight = 1) +
  scale_colour_focus() +
  scale_x_continuous(limits = c(-15.5, 11), breaks = seq(-15, 10, 5),
                     labels = ~ num1(.x, "%.0f"), expand = c(0, 0)) +
  scale_y_continuous(breaks = euro_medians$base + 1.6, labels = euro_medians$label,
                     limits = c(0, 14.1), expand = c(0, 0)) +
  labs(title = paste0("The Safari ratio fell in ", sum(euro_dots$change < 0), " of ", nrow(euro_dots), " European countries"),
       subtitle = "Each dot shows the change in one country's average Safari ratio after March 2024. The dashed lines mark the group medians.",
       x = "Change in the Safari ratio (points)", y = NULL,
       caption = paste0("Safari ratio = 100 × Safari's share of mobile page views ÷ iOS's share. April 2024–August 2026 compared with January 2022–February 2024.\n",
                        "Each country counts once. Kosovo's series starts in June 2022. The comparison excludes microstates and territories. Source: Statcounter Global Stats.")) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = col[["grid"]], linewidth = 0.35),
        axis.text.y = element_text(size = 10, colour = col[["ink"]], lineheight = 1.1))

# 9. Every DMA decision over time (Exercise 2, revised after its feedback) ----------------------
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
         tooltip = paste0("<b>", format(date, "%d %b %Y"), " · ", stage, "</b><br>", detail)) %>%
  # a count sits to the right of its mark, or to the left where the next mark or the policy line is in the way
  group_by(row) %>%
  mutate(left = map_lgl(seq_along(date), ~ any(date > date[.x] & date < date[.x] + 50 & abs(y - y[.x]) < 0.1)) |
           abs(as.numeric(date + 20 - policy_date)) < 12) %>%
  ungroup()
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
  geom_text(data = timeline, aes(date + if_else(left, -20, 20), y, label = label, hjust = if_else(left, 1, 0)),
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
  # legend keys drawn as the marks are: a diamond for a final decision, a hollow circle for a procedural one
  guides(shape = guide_legend(order = 1, nrow = 1, override.aes = list(size = 3)),
         colour = guide_legend(order = 2, nrow = 1,
                               override.aes = list(shape = c(16, 16, 18, 1), size = c(3.6, 3.6, 5, 3.2)))) +
  labs(title = "Proceedings opened within three weeks; the first final decisions took a year",
       subtitle = "Every formal decision in the European Commission's DMA case register, September 2023 to April 2026",
       x = NULL, y = NULL,
       caption = paste0("Each mark is one or more decisions on the same day; a number gives the count when it is more than one. ",
                        "Diamond: final decision. Hollow: procedural.\n",
                        "Source: European Commission, Digital Markets Act case register, all cases, exported 29 May 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_line(colour = col[["grid"]], linewidth = 0.3),
        axis.text.y = element_text(size = 10, colour = col[["ink"]]),
        legend.position = "bottom", legend.box = "vertical", legend.box.just = "left",
        legend.spacing.y = unit(1, "pt"), legend.margin = margin(0, 0, 0, 0),
        legend.text = element_text(size = 9), legend.title = element_text(size = 9.5))

# 10. Formal proceedings by protection, and whether Australia's proposal covers it ---------------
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
