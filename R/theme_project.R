# theme_project.R
# Visual system for the PPOL 5202 portfolio on the EU Digital Markets Act (DMA).
# Zhiyang (Chris) Cheng, Fall 2026.
#
# Version 2 (December 2026, final project). Two colours changed after the Exercise 3
# feedback: "missing" is now neutral gray instead of sand, so no data never looks like a
# small value, and an increase is purple instead of blue, so blue marks only the focus.
#
# Use: source("theme_project.R") from a clean R session, then add theme_project()
# and the scale_*() helpers below to a ggplot. Only ggplot2 is required. If the
# systemfonts and ragg packages are installed, the font stack is used; otherwise
# the theme falls back to R's default sans-serif font.

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("theme_project.R needs ggplot2: install.packages(\"ggplot2\")")
}
library(ggplot2)

# 1. Core colours: one name per job --------------------------------------------
project_colors <- c(
  ink           = "#1F2A33", # titles and body text
  ink_soft      = "#4F5B66", # subtitles, axis text, captions, labels of context series
  paper         = "#FFFFFF", # background
  grid          = "#E3E7EA", # gridlines and panel rules
  context       = "#87929C", # lines and points that give context
  context_light = "#CDD3D8", # bars, tiles and areas that give context
  reference     = "#5F6B75", # reference rules, such as the March 2024 policy date
  focus         = "#1660A8", # the one entity the title's claim is about
  missing       = "#B8B8B8"  # no data, or a value not yet verified
)

# 2. Domain palettes: decided once for every variable coloured more than once ----
project_palettes <- list(
  # The entity at the centre of the claim against everything else.
  focus_context = c(focus = "#1660A8", context = "#87929C"),
  # Contestability Index legal scores: three ordered levels, not a continuum.
  legal_score = c("None (0)" = "#EAF4F1", "Partial (0.5)" = "#6FB7A5",
                  "Full (1)" = "#16695A"),
  # What the DMA did to each protection in EU law, compared with December 2023.
  dma_change = c("New under the DMA" = "#16695A",
                 "Strengthened by the DMA" = "#6FB7A5",
                 "Already in EU law before the DMA" = "#CDD3D8"),
  # How far a DMA compliance proceeding has gone: ordered stages, light to dark.
  # Designation-track decisions are drawn in context gray and told apart by shape.
  enforcement_stage = c("Proceedings opened" = "#A98ACF",
                        "Preliminary findings" = "#6E48A5",
                        "Final decision" = "#3A1B66",
                        "Other procedural decision" = "#87929C"),
  # Before-after differences: decrease, no change, increase.
  difference = c(decrease = "#A3501B", none = "#F2EFEA", increase = "#8073AC")
)

# 3. Typography: one typeface, specified as a fallback stack -----------------------
project_font_stack <- c("Helvetica Neue", "Arial", "Liberation Sans")

# Return the first font in the stack that this machine can draw, or "sans".
# Named system fonts need both systemfonts (to find them) and ragg (to draw them).
project_font <- function(stack = project_font_stack) {
  if (!requireNamespace("systemfonts", quietly = TRUE) ||
      !requireNamespace("ragg", quietly = TRUE)) {
    return("sans")
  }
  installed <- unique(systemfonts::system_fonts()$family)
  available <- stack[stack %in% installed]
  if (length(available)) available[[1]] else "sans"
}

# Text sizes in points, one per level of the hierarchy.
project_type <- list(title = 16, subtitle = 11.5, strip = 11, axis_title = 10,
                     axis_text = 9.5, label = 10, annotation = 9, caption = 8.5)

# geom_text() sizes are in millimetres; convert from points.
pt_to_mm <- function(pt) pt / ggplot2::.pt

# 4. The theme ------------------------------------------------------------------
theme_project <- function(base_size = 11, base_family = project_font()) {
  col <- project_colors
  sz <- project_type
  out <- theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    theme(
      text = element_text(family = base_family, colour = col[["ink"]],
                          size = base_size),
      plot.title = element_text(size = sz$title, face = "bold", hjust = 0,
                                colour = col[["ink"]], margin = margin(b = 4)),
      plot.subtitle = element_text(size = sz$subtitle, hjust = 0, lineheight = 1.15,
                                   colour = col[["ink_soft"]], margin = margin(b = 10)),
      plot.caption = element_text(size = sz$caption, hjust = 0, lineheight = 1.2,
                                  colour = col[["ink_soft"]], margin = margin(t = 12)),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.background = element_rect(fill = col[["paper"]], colour = NA),
      panel.background = element_rect(fill = col[["paper"]], colour = NA),
      panel.grid.major.y = element_line(colour = col[["grid"]], linewidth = 0.35),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.spacing = grid::unit(1.2, "lines"),
      axis.title = element_text(size = sz$axis_title, colour = col[["ink_soft"]]),
      axis.title.y = element_text(size = sz$axis_title, colour = col[["ink_soft"]],
                                  angle = 90, margin = margin(r = 8)),
      axis.text = element_text(size = sz$axis_text, colour = col[["ink_soft"]]),
      axis.ticks = element_blank(),
      strip.text = element_text(size = sz$strip, face = "bold", hjust = 0,
                                colour = col[["ink"]], margin = margin(b = 4)),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_text(size = sz$axis_title, colour = col[["ink_soft"]]),
      legend.text = element_text(size = sz$axis_text, colour = col[["ink"]]),
      plot.margin = margin(12, 16, 10, 10),
      complete = TRUE
    )
  # ggplot2 4.0 and later: geom_text() and other layers inherit the font and ink.
  if (utils::packageVersion("ggplot2") >= "4.0.0") {
    out <- out + theme(geom = element_geom(ink = col[["ink"]], paper = col[["paper"]],
                                           accent = col[["focus"]],
                                           family = base_family,
                                           fontsize = sz$label))
  }
  out
}

# 5. Scales: each domain palette as a ready-made ggplot2 scale -------------------
# Map a variable with the values "focus" and "context".
scale_colour_focus <- function(...) {
  scale_colour_manual(values = project_palettes$focus_context, guide = "none", ...)
}
scale_fill_focus <- function(...) {
  scale_fill_manual(values = project_palettes$focus_context, guide = "none", ...)
}
scale_fill_legal_score <- function(...) {
  scale_fill_manual(values = project_palettes$legal_score,
                    na.value = project_colors[["missing"]], drop = FALSE, ...)
}
scale_fill_dma_change <- function(...) {
  scale_fill_manual(values = project_palettes$dma_change, drop = FALSE, ...)
}
scale_colour_stage <- function(...) {
  scale_colour_manual(values = project_palettes$enforcement_stage, drop = FALSE, ...)
}
scale_fill_stage <- function(...) {
  scale_fill_manual(values = project_palettes$enforcement_stage, drop = FALSE, ...)
}
# Designation-track decisions: one shape per outcome, all in context gray.
project_shapes <- c("Designation decision or review" = 16,
                    "Rebuttal accepted (not designated)" = 1,
                    "Market investigation opened" = 17)
scale_shape_designation <- function(...) {
  scale_shape_manual(values = project_shapes, drop = FALSE, ...)
}
scale_fill_difference <- function(...) {
  pal <- project_palettes$difference
  scale_fill_gradient2(low = pal[["decrease"]], mid = pal[["none"]],
                       high = pal[["increase"]], midpoint = 0,
                       na.value = project_colors[["missing"]], ...)
}

# 6. Convention helpers -----------------------------------------------------------
# The date the DMA's obligations began to apply to the first gatekeepers.
policy_date <- as.Date("2024-03-07")

# The policy-date rule: the same dashed line in every chart that spans March 2024.
policy_rule <- function(date = policy_date) {
  geom_vline(xintercept = date, linetype = "22", linewidth = 0.45,
             colour = project_colors[["reference"]])
}

# Its label. `data` needs the facet variable(s) and a `label` column, so that
# panels outside the EU can say "EU date" instead of repeating the full label.
policy_label <- function(data = NULL, label = "DMA obligations apply (EU)",
                         date = policy_date, y = Inf) {
  if (is.null(data)) data <- data.frame(label = label)
  geom_text(data = data, aes(x = date, y = y, label = label), inherit.aes = FALSE,
            hjust = -0.04, vjust = 1.3, size = pt_to_mm(project_type$annotation),
            fontface = "italic", colour = project_colors[["ink_soft"]],
            family = project_font())
}

# Caption sentences that conventions require whenever these data appear.
project_notes <- c(
  page_views = "Statcounter shares count page views on sites that use its tracker, not people or devices.",
  eu_weights = "EU-27: member-state shares weighted by population × internet-use rate, ages 16–74 (Eurostat)."
)
