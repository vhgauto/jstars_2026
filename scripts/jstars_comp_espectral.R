library(tidyverse)
library(ggh4x)
library(ggtext)

banda_orden <- c(
  "B01",
  "B02",
  "B03",
  "B04",
  "B05",
  "B06",
  "B07",
  "B08",
  "B8A",
  "B11",
  "B12"
)

d_gis <- read_csv("datos/jstars_reflect_comb.csv", show_col_types = FALSE) |>
  mutate(banda = fct(banda, banda_orden))

f_cero <- function(x) if_else(x == 0, "0", as.character(x))

ejes_x <- list(
  scale_x_continuous(limits = c(0, .3), labels = f_cero),
  scale_x_continuous(limits = c(0, .3), labels = f_cero),
  scale_x_continuous(limits = c(0, .4), labels = f_cero),
  scale_x_continuous(limits = c(0, .5), labels = f_cero),
  scale_x_continuous(limits = c(0, .5), labels = f_cero),
  scale_x_continuous(limits = c(0, .4), labels = f_cero),
  scale_x_continuous(limits = c(0, .4), labels = f_cero),
  scale_x_continuous(limits = c(0, .4), labels = f_cero),
  scale_x_continuous(limits = c(0, .4), labels = f_cero),
  scale_x_continuous(limits = c(0, .3), labels = f_cero),
  scale_x_continuous(limits = c(0, .3), labels = f_cero)
)

ejes_y <- list(
  scale_y_continuous(limits = c(0, .3), labels = f_cero),
  scale_y_continuous(limits = c(0, .3), labels = f_cero),
  scale_y_continuous(limits = c(0, .4), labels = f_cero),
  scale_y_continuous(limits = c(0, .5), labels = f_cero),
  scale_y_continuous(limits = c(0, .5), labels = f_cero),
  scale_y_continuous(limits = c(0, .4), labels = f_cero),
  scale_y_continuous(limits = c(0, .4), labels = f_cero),
  scale_y_continuous(limits = c(0, .4), labels = f_cero),
  scale_y_continuous(limits = c(0, .4), labels = f_cero),
  scale_y_continuous(limits = c(0, .3), labels = f_cero),
  scale_y_continuous(limits = c(0, .3), labels = f_cero)
)

# s2_colores <- c(`S2-ACOLITE` = "#e66101", `S2-HLS` = "#5e3c99")
s2_colores <- c(`S2-ACOLITE` = "#fdb863", `S2-HLS` = "#b2abd2")
s2_formas <- c(`S2-ACOLITE` = 21, `S2-HLS` = 24)

g <- d_gis |>
  pivot_longer(
    cols = c(reflect_acolite, reflect_hls),
    values_to = "reflect",
    names_to = "tipo"
  ) |>
  mutate(tipo = str_replace(tipo, "reflect_", "S2-")) |>
  mutate(tipo = toupper(tipo)) |>
  ggplot(aes(reflect_s2, reflect, fill = tipo, shape = tipo)) +
  geom_abline(color = "darkgrey", linetype = 2, linewidth = .2) +
  geom_point(alpha = .8, color = "black", stroke = .1) +
  facet_wrap(vars(banda), nrow = 4, axes = "all", scales = "free") +
  facetted_pos_scales(x = ejes_x, y = ejes_y) +
  coord_cartesian(clip = "off") +
  scale_fill_manual(values = s2_colores) +
  scale_shape_manual(values = s2_formas) +
  labs(x = "ρ<sub>w</sub>, S2-Sen2Cor", y = NULL) +
  guides(
    color = guide_legend(override.aes = list(size = 1.5, alpha = 1)),
    shape = guide_legend(override.aes = list(size = 1.5, alpha = 1))
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 6) +
  theme_sub_panel(
    grid.major = element_line(linewidth = .1, color = "lightgrey"),
    background = element_blank(),
    border = element_rect(color = "black", linewidth = .2)
  ) +
  theme_sub_axis(
    ticks = element_blank(),
    text = element_text(color = "black")
  ) +
  theme_sub_axis_bottom(title = element_markdown()) +
  theme_sub_axis_left(text = element_text(margin = margin(r = 1))) +
  theme_sub_plot(
    background = element_blank(),
    margin = margin_auto(1)
  ) +
  theme_sub_strip(
    background = element_blank(),
    text = element_text(margin = margin_auto(1), vjust = 0)
  ) +
  theme_sub_legend(
    title = element_blank(),
    text = element_text(size = 6),
    position = "inside",
    key = element_blank(),
    key.height = unit(4, "pt"),
    key.width = unit(4, "pt"),
    key.spacing.y = unit(2, "pt"),
    background = element_blank(),
    position.inside = c(.85, .1)
  )

ggplot2::ggsave(
  plot = g,
  filename = "fig/comp_espectral.pdf",
  width = 1500,
  height = 2200,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/comp_espectral.pdf")

# d_gis |>
#   pivot_longer(cols = reflect_acolite:reflect_hls, values_to = "reflect") |>
#   ggplot(aes(x = reflect_s2, y = reflect)) +
#   geom_abline() +
#   geom_hex() +
#   # geom_point() +
#   facet_grid(rows = vars(banda), cols = vars(name)) +
#   coord_equal()
