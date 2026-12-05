# 1. SETUP AND INPUT DATA

# =============================================================================

if (!requireNamespace("ggplot2", quietly = TRUE)) {

  stop("Install ggplot2 first: install.packages('ggplot2')")

}

library(ggplot2)  # Figure 1

library(grid)     # Figure 2; built into R

out_dir <- "SDS365_figure_outputs"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# DIRECT SOURCE OF PLOTTED VALUES:

# Table 1, "Summary Statistics for NCAA Division I Women's Volleyball Teams

# (2020-2024)"

# Units matter:

# winning percentage is on a 0-100 scale, not a 0-1 proportion.

summary_stats <- data.frame(

  variable = c("Average team height", "Win percentage"),

  mean     = c(70.68, 49.2),

  sd       = c(0.95, 21.0),

  min      = c(67.27, 0.0),

  max      = c(73.77, 97.0),

  unit     = c("inches", "percent"),

  n_team_seasons = c(1659L, 1659L),

  stringsAsFactors = FALSE

)

# Save the exact input data alongside the figures for reproducibility.

write.csv(

  summary_stats,

  file = file.path(out_dir, "summary_statistics.csv"),

  row.names = FALSE

)

# A row for each variable to be visualized.

height <- summary_stats[summary_stats$variable == "Average team height", ]

win    <- summary_stats[summary_stats$variable == "Win percentage", ]


# 2. FIGURE 1 - DISTRIBUTION OF AVERAGE TEAM HEIGHT (MODELED)

# =============================================================================

# Input: reported height mean = 70.68 in, SD = 0.95 in, n = 1,659.

#

# dnorm(x, mean, sd) generates a theoretical NORMAL PROBABILITY DENSITY.

# It does not reconstruct original team heights or histogram bin counts.


height_mean <- height$mean

height_sd   <- height$sd

height_low  <- height_mean - height_sd  # 69.73 in

height_high <- height_mean + height_sd # 71.63 in

full_x <- seq(66.7, 74.3, length.out = 2000)

curve_data <- data.frame(

  avg_height_in = full_x,

  density = dnorm(full_x, mean = height_mean, sd = height_sd)

)

central_x <- seq(height_low, height_high, length.out = 500)

center_data <- data.frame(

  avg_height_in = central_x,

  density = dnorm(central_x, mean = height_mean, sd = height_sd)

)

fig1 <- ggplot(curve_data, aes(x = avg_height_in, y = density)) +

  geom_area(fill = "#DCEAF5", alpha = 0.95) +

  geom_area(data = center_data, fill = "#E5CEB7", alpha = 0.95) +

  geom_line(color = "#217DB8", linewidth = 1.5) +

  geom_vline(

    xintercept = c(height_low, height_high),

    color = "#50A8D3", linetype = "dotted", linewidth = 0.9

  ) +

  geom_vline(

    xintercept = height_mean,

    color = "#217DB8", linetype = "dashed", linewidth = 1.1

  ) +

  annotate("text", x = height_mean, y = 0.47,

           label = sprintf("Mean: %.2f in", height_mean),

           fontface = "bold", size = 5.5) +

  annotate("text", x = height_low, y = 0.08,

           label = sprintf("%.2f in", height_low), size = 4.3) +

  annotate("text", x = height_high, y = 0.08,

           label = sprintf("%.2f in", height_high), size = 4.3) +

  annotate("text", x = 74.2, y = 0.50,

           label = sprintf("SD: %.2f in", height_sd),

           hjust = 1, size = 4.3) +

  annotate(

    "text", x = 74.2, y = 0.465,

    label = sprintf("Reported range: %.2f-%.2f in", height$min, height$max),

    hjust = 1, size = 4.1

  ) +

  labs(

    title = "Distribution of Average Team Height",

    subtitle = paste0(

      "NCAA Division I women's volleyball  |  2020-2024  |  ",

      format(height$n_team_seasons, big.mark = ","),

      " team-seasons"

    ),

    x = "Average team roster height (inches)",

    y = "Relative density (modeled)"

  ) +

  scale_x_continuous(

    breaks = 67:74, limits = c(66.7, 74.3), expand = c(0, 0)

  ) +

  scale_y_continuous(breaks = NULL, expand = c(0, 0)) +

  coord_cartesian(ylim = c(0, 0.53)) +

  theme_minimal(base_size = 14) +

  theme(

    plot.title = element_text(size = 22, face = "bold", color = "#15374A"),

    plot.subtitle = element_text(size = 13, color = "#506475"),

    axis.title = element_text(size = 14, color = "#15374A"),

    axis.text.x = element_text(size = 12, color = "#526575"),

    panel.grid.major.y = element_blank(),

    panel.grid.minor = element_blank(),

    plot.margin = margin(25, 25, 20, 25)

  )

ggsave(

  filename = file.path(out_dir, "Figure_1_Average_Team_Height_Distribution.png"),

  plot = fig1, width = 13.5, height = 6.5, dpi = 300, bg = "white"

)



# 3. FIGURE 2 - TEAM HEIGHT VS. WINNING PERCENTAGE (SUMMARY GRAPH)

# =============================================================================

# Both rows of Table 1 are used.

#

# Each horizontal graphic shows:

#   Thin light line: observed minimum to maximum

#   Thick color bar: mean +/- 1 SD

#   Large outlined dot: mean

#   Small end dots: minimum and maximum

#

# This is a summary-statistics visualization, NOT a statistical boxplot and

# NOT an empirical test of correlation between height and winning.


navy        <- "#15374A"

teal        <- "#167D86"

height_blue <- "#61A4B0"

win_orange  <- "#D47B49"

pale        <- "#B9CDD0"

end_gray    <- "#435D6C"

grid_gray   <- "#E9EFF0"

label_gray  <- "#6E7D89"

# Place text in the 0-to-1 coordinate system of the graphic.

put_text <- function(label, x, y, size = 15, color = navy,

                     bold = FALSE, justification = "left") {

  grid.text(

    label,

    x = unit(x, "npc"),

    y = unit(y, "npc"),

    just = justification,

    gp = gpar(

      fontfamily = "sans",

      col = color,

      fontsize = size,

      fontface = if (bold) "bold" else "plain"

    )

  )

}

# Convert an observed data value into a horizontal position on the canvas.

map_x <- function(value, limits, left, right) {

  left + (value - limits[1]) / diff(limits) * (right - left)

}

# Draw one horizontal min-max / mean +/- 1 SD panel.

draw_panel <- function(stats, x_limits, x_ticks, x_left, x_right,

                       y, bar_color, heading, sd_label, percent = FALSE) {

  accent <- if (percent) win_orange else teal

  format_value <- if (percent) {

    function(z) sprintf("%.1f%%", z)

  } else {

    function(z) sprintf('%.2f"', z)

  }

  put_text(heading, 0.047, y + 0.145, size = 18, bold = TRUE)

  put_text(sd_label, 0.952, y + 0.139,

           size = 15, color = accent, bold = TRUE,

           justification = "right")

  # Reference gridlines and tick labels.

  for (tick in x_ticks) {

    tick_x <- map_x(tick, x_limits, x_left, x_right)

    grid.lines(

      x = unit(c(tick_x, tick_x), "npc"),

      y = unit(c(y - 0.095, y + 0.089), "npc"),

      gp = gpar(col = grid_gray, lwd = 0.85)

    )

    put_text(as.character(tick), tick_x, y - 0.112,

             size = 12, color = label_gray, justification = "center")

  }

  # X locations computed directly from the reported input statistics.

  min_x  <- map_x(stats$min, x_limits, x_left, x_right)

  max_x  <- map_x(stats$max, x_limits, x_left, x_right)

  mean_x <- map_x(stats$mean, x_limits, x_left, x_right)

  sd_lo  <- map_x(stats$mean - stats$sd, x_limits, x_left, x_right)

  sd_hi  <- map_x(stats$mean + stats$sd, x_limits, x_left, x_right)

  # Range from the minimum to the maximum.

  grid.lines(

    x = unit(c(min_x, max_x), "npc"),

    y = unit(c(y, y), "npc"),

    gp = gpar(col = pale, lwd = 7, lineend = "round")

  )

  # Thicker colored mean +/- 1 standard deviation bar.

  grid.lines(

    x = unit(c(sd_lo, sd_hi), "npc"),

    y = unit(c(y, y), "npc"),

    gp = gpar(col = bar_color, lwd = 21, lineend = "round")

  )

  # Observed min/max endpoints.

  for (endpoint in c(min_x, max_x)) {

    grid.circle(

      x = unit(endpoint, "npc"), y = unit(y, "npc"),

      r = unit(0.0067, "snpc"),

      gp = gpar(fill = end_gray, col = "white", lwd = 1.1)

    )

  }

  # Mean marker: outlined in white for contrast.

  grid.circle(

    x = unit(mean_x, "npc"), y = unit(y, "npc"),

    r = unit(0.012, "snpc"),

    gp = gpar(fill = bar_color, col = "white", lwd = 2.5)

  )

  # Text annotations for mean, minimum, and maximum.

  put_text(paste0("MEAN\n", format_value(stats$mean)), mean_x, y + 0.066,

           size = 16, bold = TRUE, justification = "center")

  put_text(paste0("MIN\n", format_value(stats$min)), min_x, y - 0.070,

           size = 13, color = label_gray, justification = "center")

  put_text(paste0("MAX\n", format_value(stats$max)), max_x, y - 0.070,

           size = 13, color = label_gray, justification = "center")

}

# Draw both panels together in one high-resolution PNG.

png(

  filename = file.path(out_dir, "Figure_2_Height_and_Winning_Summary.png"),

  width = 2400, height = 1370, res = 220, bg = "white"

)

grid.newpage()

# White background and subtle frame.

grid.rect(gp = gpar(fill = "white", col = NA))

grid.rect(

  x = 0.5, y = 0.5, width = 0.95, height = 0.942,

  gp = gpar(fill = NA, col = "#E6E9EB", lwd = 1)

)

# Title block.

put_text("FIGURE 2  /  2020-2024 TEAM-LEVEL DESCRIPTIVES",

         0.038, 0.925, size = 14, color = teal, bold = TRUE)

put_text("Team height varies much less than winning percentage",

         0.038, 0.859, size = 23, bold = TRUE)

# Top: average roster height.

draw_panel(

  stats = height,

  x_limits = c(67, 74),

  x_ticks = 67:74,

  x_left = 0.117, x_right = 0.884, y = 0.596,

  bar_color = height_blue,

  heading = "Average roster height (inches)",

  sd_label = sprintf("SD = %.2f in", height$sd)

)

# Bottom: team winning percentage.

draw_panel(

  stats = win,

  x_limits = c(0, 100),

  x_ticks = seq(0, 100, by = 20),

  x_left = 0.093, x_right = 0.905, y = 0.257,

  bar_color = win_orange,

  heading = "Team win percentage",

  sd_label = sprintf("SD = %.1f percentage points", win$sd),

  percent = TRUE

)

dev.off()

print(summary_stats, row.names = FALSE)
