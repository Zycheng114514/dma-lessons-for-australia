# 02_figures.R
# Builds the five ggplot figures from the tables in data/processed. index.qmd makes them
# interactive with ggiraph.
# Source it after R/theme_project.R:  source("R/02_figures.R")

library(tidyverse)
library(ggiraph)

col <- project_colors
font <- project_font()

# Text for tooltips: keep it short and safe inside HTML
shorten <- function(x, n = 320) if_else(str_length(x) > n, paste0(str_sub(x, 1, n), "…"), x)
html <- function(x) str_replace_all(x, c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;", "\n" = "<br>"))
two <- function(x) sprintf("%.2f", round(x + 1e-9, 2))  # round half up, as the index's documents do
# Numbers a reader sees take a true minus sign (−), not a hyphen
num1 <- function(x, format = "%.1f") str_replace(sprintf(format, x), "-", "\u2212")
minus <- function(text) str_replace_all(text, "(?<=[ (])-(?=\\d)", "\u2212")  # in running text; leaves "EU-27" alone

index_scores <- read_csv("data/processed/index_scores.csv", show_col_types = FALSE)
legal_scores <- read_csv("data/processed/legal_scores.csv", show_col_types = FALSE)
market_scores <- read_csv("data/processed/market_scores.csv", show_col_types = FALSE)
country_month <- read_csv("data/processed/country_month.csv", show_col_types = FALSE)
country_change <- read_csv("data/processed/country_change.csv", show_col_types = FALSE)

# 1. Compare the two scores within each market at each observation, on identical scales.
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

# 2. One dot per country. Stack close values without changing their x positions.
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

# 3. Users: the monthly EU–Australia gap and the two six-month comparisons --------------------
# The rollout month is shown on the time axis but is outside both windows.
comparison_months <- country_month %>%
  filter(iso2 %in% c("EU27", "AU")) %>%
  mutate(window = case_when(between(month, "2024-04", "2024-09") ~ "early",
                            between(month, "2026-03", "2026-08") ~ "late"))
# One observation per month for the weighted EU series and Australia.
stopifnot(n_distinct(comparison_months$iso2) == 2,
          !anyDuplicated(comparison_months[c("iso2", "month")]),
          all(table(comparison_months$iso2, comparison_months$month) == 1),
          !anyNA(comparison_months$ratio))

monthly_gap <- comparison_months %>%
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

# 4. Compliance decisions only. Connect the opening and closure of the iOS choice case.
decisions <- read_csv("data/processed/dma_decisions.csv", show_col_types = FALSE) %>%
  filter(stage %in% names(project_palettes$enforcement_stage))
ios_case <- decisions %>% filter(case == "DMA.100185") %>% arrange(date)
stopifnot(nrow(ios_case) == 2, ios_case$type[2] == "Closure decision")
timeline <- decisions %>%
  group_by(company, date, stage) %>%
  summarise(n = n(), detail = paste(paste0(case, " · ", html(type)), collapse = "<br>"),
            .groups = "drop") %>%
  mutate(company = factor(company, levels = c("Alphabet", "Meta", "Apple")),
         y = as.numeric(company) + case_when(stage == "Other procedural decision" ~ -0.2,
                                             stage == "Preliminary findings" ~ 0.15,
                                             TRUE ~ 0),
         tooltip = paste0("<b>", company, " · ", format(date, "%d %b %Y"), "</b><br>", detail),
         stage = factor(stage, levels = names(project_palettes$enforcement_stage)))

fig_timeline <- ggplot(timeline) +
  policy_rule() +
  policy_label(label = "7 March 2024    DMA obligations apply") +
  annotate("segment", x = ios_case$date[1], xend = ios_case$date[2], y = 3.24, yend = 3.24,
           colour = col[["focus"]], linewidth = 0.7) +
  annotate("segment", x = ios_case$date, xend = ios_case$date, y = 3.1, yend = 3.27,
           colour = col[["focus"]], linewidth = 0.7) +
  annotate("text", x = mean(ios_case$date), y = 3.44, label = "iOS choice case · 13 months",
           colour = col[["focus"]], family = font, fontface = "bold", size = 3.9) +
  geom_point_interactive(aes(date, y, colour = stage, tooltip = tooltip,
                             data_id = paste(company, date, stage), size = stage == "Final decision"),
                         shape = if_else(timeline$stage == "Final decision", 18,
                                         if_else(timeline$stage == "Other procedural decision", 1, 16))) +
  geom_text(data = filter(timeline, n > 1), aes(date, y - 0.21, label = n),
            size = pt_to_mm(9), colour = col[["ink_soft"]], family = font) +
  scale_colour_stage(name = NULL) +
  scale_size_manual(values = c(`FALSE` = 3.8, `TRUE` = 5.6), guide = "none") +
  scale_x_date(breaks = seq(as.Date("2024-03-01"), as.Date("2026-03-01"), by = "3 months"),
               date_labels = "%b %Y", limits = as.Date(c("2024-02-01", "2026-06-01"))) +
  scale_y_continuous(breaks = 1:3, labels = levels(timeline$company), limits = c(0.55, 3.95),
                     expand = expansion(mult = 0)) +
  guides(colour = guide_legend(nrow = 1, override.aes = list(shape = c(16, 16, 18, 1),
                                                             size = c(3.6, 3.6, 5, 3.2)))) +
  labs(title = "The iOS case stayed open for just over a year",
       subtitle = "Formal DMA compliance decisions by company. Numbers below a mark count decisions of the same type on that day.",
       x = NULL, y = NULL,
       caption = paste0("The bracket follows Apple’s iOS case (DMA.100185). Diamonds include closures and findings of non-compliance.\n",
                        "Source: European Commission DMA case register, exported 29 May 2026.")) +
  theme_project() +
  theme(panel.grid.major.y = element_line(colour = col[["grid"]], linewidth = 0.3),
        axis.text.y = element_text(size = 11, colour = col[["ink"]]),
        legend.position = "bottom", legend.justification = "left", legend.text = element_text(size = 10))

# 5. The three switching protections covered by the iOS case and Australia's proposal.
switching <- read_csv("data/processed/proceedings.csv", show_col_types = FALSE) %>%
  filter(case == "DMA.100185") %>%
  inner_join(filter(legal_scores, place == "Australia"), by = "mechanism_id") %>%
  arrange(mechanism_id)
stopifnot(nrow(switching) == 3, all(str_detect(switching$pipeline, "Digital Competition Regime")))
scorecard <- market_scores %>%
  semi_join(switching, by = "mechanism_id") %>%
  mutate(market = factor(market, levels = market_order),
         mechanism = factor(mechanism, levels = rev(switching$mechanism)),
         gain = after - before,
         label = if_else(gain == 0, "No change", paste0("+", gain)),
         tooltip = paste0("<b>", market, " · ", html(mechanism), "</b><br>",
                          before, " in Dec 2023 → ", after, " in Jul 2026<br><br>", html(shorten(evidence, 370))))
stopifnot(nrow(scorecard) == 9, all(scorecard$status == "scored"))
fig_scorecard <- ggplot(scorecard, aes(market, mechanism)) +
  geom_tile_interactive(aes(fill = gain, tooltip = tooltip, data_id = mechanism),
                        colour = col[["paper"]], linewidth = 1.2) +
  geom_text(aes(label = label), size = pt_to_mm(12), colour = col[["ink"]], family = font, fontface = "bold") +
  scale_fill_gradient(low = project_palettes$difference[["none"]], high = "#A79ACA",
                      limits = c(0, 1), guide = "none") +
  scale_x_discrete(position = "top", expand = expansion(add = 0.5)) +
  scale_y_discrete(labels = c("Service removal" = "Remove an app", "Active choice" = "Choose a service",
                              "Default-setting restrictions" = "Change a default"), expand = expansion(add = 0.5)) +
  labs(title = "All three markets gained half a point for offering a choice",
       subtitle = "Change in EU market scores from December 2023 to July 2026 for three measures in Australia’s proposal.",
       caption = "Scores range from 0 to 1. A gain of 0.5 represents one step on the scale.\nSource: Contestability Index, market layer (Cheng, Xu and Yakout), 24 September 2026.",
       x = NULL, y = NULL) +
  theme_project() +
  theme(panel.grid = element_blank(), axis.text = element_text(size = 11, colour = col[["ink"]]))
