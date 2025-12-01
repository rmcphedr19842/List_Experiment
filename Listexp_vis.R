###
###List Experiment 2025 ----
###

### ----  Packages ----
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(grid)
library(forcats)
library(svglite)

setwd("C:/Users/McPhedranR/OneDrive - Verian Group/Desktop/Self-funded scams")

# ---- Data ----
df <- tibble::tibble(
  subpop = c(
    "Total (n = 855)",
    "Primary & Industrial Services (n = 217)",
    "Professional & Business Services (n = 300)",
    "Public, Education, Health & Social Services (n = 122)",
    "Retail, Trade, Transport, Tourism & Hospitality (n = 201)"
  ),
  list_prev   = c(0.401, 0.403, 0.461, 0.520, 0.267),
  direct_prev = c(0.331, 0.350, 0.360, 0.279, 0.294)
) %>%
  mutate(
    bias       = list_prev - direct_prev,
    bias_pp    = round(bias * 100, 1),
    bias_label = sprintf("%+.1f pp bias", bias_pp),
    mid        = (list_prev + direct_prev) / 2
  ) %>%
  mutate(order_sort = if_else(subpop == "Total (n = 855)", 1, 2)) %>%
  arrange(order_sort, desc(bias)) %>%
  mutate(subpop = factor(subpop, levels = rev(subpop)))

# Long format for endpoints
df_long <- df %>%
  pivot_longer(c(list_prev, direct_prev),
               names_to = "method", values_to = "prev") %>%
  mutate(method = recode(method,
                         list_prev   = "List experiment",
                         direct_prev = "Direct question"))

# Custom fill colours for legend (methods)
fill_cols <- c(
  "List experiment"   = "#bcbddc",
  "Direct question"   = "#9ebcda"
)

# Subgroup line colours (no legend)
subgroup_colours <- c(
  "Total (n = 855)"                                      = "#c6dbef",
  "Primary & Industrial Services (n = 217)"              = "#c6dbef",
  "Professional & Business Services (n = 300)"           = "#c6dbef",
  "Public, Education, Health & Social Services (n = 122)"= "#c6dbef",
  "Retail, Trade, Transport, Tourism & Hospitality (n = 201)" = "#c6dbef"
)

# ---- Plot ----
plotlist <-ggplot() +
  geom_segment(
    data = df,
    aes(y = subpop, yend = subpop, x = direct_prev, xend = list_prev,
        color = subpop),
    linewidth = 2, show.legend = FALSE
  ) +
  geom_point(
    data = df_long,
    aes(x = prev, y = subpop, fill = method),
    size = 4, shape = 21, color = "white", stroke = 2
  ) +
  geom_text(
    data = df_long,
    aes(x = prev, y = subpop, label = percent(prev, accuracy = 0.1)),
    fontface = "bold", vjust = -1.1, size = 3
  ) +
  geom_label(
    data = df,
    aes(x = mid, y = subpop, label = bias_label),
    label.size = 0, fill = "#deebf7", color = "black",
    label.r = unit(8, "pt"), label.padding = unit(c(3, 8, 3, 8), "pt"),
    size = 2, vjust = 1.75
  ) +
  scale_fill_manual(name = NULL, values = fill_cols) +
  scale_color_manual(name = NULL, values = subgroup_colours, guide = "none") +  # removes subgroup legend
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0.25, 0.55),
    breaks = seq(0.25, 0.55, 0.05),
    expand = expansion(mult = c(0.02, 0.08))
  ) +
  labs(
    x = "Estimated population prevalence",
    y = NULL
  ) +
  theme_classic(base_size = 10) +
  theme(
    plot.title    = element_text(face = "bold", size = 11),
    plot.subtitle = element_text(color = "black"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x  = element_text(face = "bold"),
    legend.position = "top",
    legend.justification = "left",
    axis.text.y = element_text(face = "bold", color = "black"),
    plot.margin = margin(10, 40, 10, 10)
  )

plotlist

svglite(
  filename = "plotlist.svg",
  width = 7,
  height = 4,
  bg = "white")
plotlist
dev.off()