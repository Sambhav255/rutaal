library(tidyverse)
library(janitor)
library(ggthemes)
library(scales)
library(grid)

# 1. LOAD AND CLEAN DATA -------------------------------------------------------
raw <- read_csv("sports-political-donations.csv") %>%
  clean_names() %>%
  mutate(amount = parse_number(amount))

# Filter out combined leagues (those with commas)
raw_single <- raw %>% filter(!str_detect(league, ","))

# 2. CALCULATE SHARES ----------------------------------------------------------
totals <- raw_single %>%
  group_by(league, election_year) %>%
  summarise(total_all = sum(amount, na.rm = TRUE), .groups = "drop")

df <- raw_single %>%
  group_by(league, election_year, party) %>%
  summarise(total = sum(amount, na.rm = TRUE), .groups = "drop") %>%
  left_join(totals, by = c("league", "election_year")) %>%
  mutate(
    share = total / total_all,
    league = factor(league, levels = c("MLB", "NASCAR", "NBA", "NFL", "NHL", "WNBA"))
  ) %>%
  filter(party %in% c("Republican", "Democrat")) %>%
  # FIXED: Democrat FIRST = BOTTOM of stack, Republican SECOND = TOP
  # This matches the target where BLUE (Democrat) is smaller on bottom, RED (Republican) is larger on top
  mutate(party = factor(party, levels = c("Democrat", "Republican")))

# 3. ANNOTATION DATA (WNBA SPECIFIC) -------------------------------------------
# Position the annotation below the WNBA panel
arrow_df <- tibble(
  league = factor("WNBA", levels = levels(df$league)),
  x = 2.85,
  xend = 3.0,
  y = 0.05,
  yend = 0.18
)

kelly_df <- tibble(
  league = factor("WNBA", levels = levels(df$league)),
  x = 1.0,
  y = -0.22,
  label = "Kelly Loeffler donated 65.5% of all\nRepublican contributions by WNBA owners"
)

# 4. PLOT GENERATION -----------------------------------------------------------
p <- ggplot(df, aes(x = factor(election_year), y = share, fill = party)) +

  # A. BASELINE - solid line at 0
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +

  # B. BARS - Democrat on bottom (blue), Republican on top (red)
  geom_col(width = 0.85, color = "white", linewidth = 0.25) +

  # C. FACETS
  facet_wrap(~league, ncol = 3) +

  # D. COLORS & LEGEND
  # Colors mapped to party names - Democrat (bottom) = blue, Republican (top) = red
  scale_fill_manual(
    values = c("Republican" = "#FF2700", "Democrat" = "#008fd5"),
    labels = c("REPUBLICANS", "DEMOCRATS")
  ) +

  # E. SCALES - reduced negative space
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 1, .25),
    limits = c(-0.35, 1),
    expand = c(0, 0)
  ) +

  # F. LABELS
  labs(
    title = "Across leagues, majority of donations go to Republicans",
    subtitle = "Share of donations from team owners in six leagues, per year, league and party",
    caption = "Donations may not sum to 100 percent due to bipartisan donations.\n\nFiveThirtyEight                                                                                    SOURCES: FEDERAL ELECTION COMMISSION, OPENSECRETS",
    x = NULL,
    y = NULL
  ) +

  # G. ANNOTATIONS (KELLY & ARROW)
  geom_text(
    data = kelly_df,
    aes(x = x, y = y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3,
    color = "grey30",
    fontface = "italic",
    lineheight = 1.1
  ) +

  geom_curve(
    data = arrow_df,
    aes(x = x, y = y, xend = xend, yend = yend),
    inherit.aes = FALSE,
    curvature = 0.3,
    arrow = arrow(length = unit(0.08, "inches"), type = "closed"),
    color = "grey30",
    linewidth = 0.4
  ) +

  # H. THEME
  theme_fivethirtyeight() +

  theme(
    # Gridlines behind bars
    panel.ontop = FALSE,

    # Remove ticks
    axis.ticks = element_blank(),
    axis.ticks.length = unit(0, "pt"),

    # Title Positioning
    plot.title.position = "plot",
    plot.title = element_text(size = 20, face = "bold", hjust = 0, color = "black"),
    plot.subtitle = element_text(size = 12, hjust = 0, color = "grey40", margin = margin(b = 15)),

    # Axis Text
    axis.text.x = element_text(size = 10, color = "grey50"),
    axis.text.y = element_text(size = 10, color = "grey50"),

    # Legend - FIXED: Remove reverse to show DEMOCRATS first, REPUBLICANS second
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 10, face = "bold"),
    legend.margin = margin(b = 10),
    legend.box.margin = margin(l = -10),

    # Strips (Facet Headers)
    strip.text = element_text(size = 14, face = "bold", color = "black"),
    strip.background = element_rect(fill = "#dcdcdc", color = NA),

    # Caption
    plot.caption = element_text(size = 8, hjust = 0, color = "grey50", margin = margin(t = 15)),
    plot.caption.position = "plot",

    # Backgrounds & Margins
    plot.background = element_rect(fill = "#f0f0f0", color = NA),
    panel.background = element_rect(fill = "#f0f0f0", color = NA),
    plot.margin = margin(15, 15, 15, 15),

    # Gridlines
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "white", linewidth = 0.8),

    # Panel spacing
    panel.spacing = unit(1, "lines")
  ) +

  # I. GUIDES - FIXED: Removed reverse=TRUE so legend shows DEMOCRATS, REPUBLICANS (left to right)
  guides(fill = guide_legend(
    title = "DONATIONS TO",
    title.position = "left",
    nrow = 1
  )) +

  # J. CLIPPING
  coord_cartesian(clip = "off")

# 5. SAVE ----------------------------------------------------------------------
ggsave("sports_donations_corrected.png", p, width = 12, height = 9, dpi = 300)

print(p)
