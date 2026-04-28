library(tidyverse)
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

d_acolite <- read_csv(
  "datos/jstars_datos_gis_acolite.csv",
  show_col_types = FALSE
) |>
  rename(reflect_acolite = reflect)

d_gis <- read_csv("datos/jstars_reflect_comb.csv", show_col_types = FALSE)

s2_colores <- c(`W` = "#fdb863", `E` = "#b2abd2")
s2_formas <- c(`S2-ACOLITE` = 21, `S2-HLS` = 24, `S2-Sen2Cor` = 23)

f_cero <- function(x) if_else(x == 0, "0", as.character(x))

g <- inner_join(
  d_acolite,
  d_gis,
  by = join_by(fecha, banda, reflect_acolite),
  relationship = "many-to-many"
) |>
  mutate(m_long = mean(longitud), .by = fecha) |>
  mutate(lado = if_else(longitud >= m_long, "E", "W")) |>
  mutate(lado = fct(lado, c("W", "E"))) |>
  mutate(banda = fct(banda, banda_orden)) |>
  pivot_longer(
    cols = starts_with("reflect"),
    values_to = "reflect",
    names_to = "tipo"
  ) |>
  reframe(
    reflect = mean(reflect, na.rm = TRUE),
    .by = c(tipo, lado, banda)
  ) |>
  mutate(tipo = str_replace(tipo, "reflect_", "S2-")) |>
  mutate(tipo = toupper(tipo)) |>
  mutate(tipo = if_else(tipo == "S2-S2", "S2-Sen2Cor", tipo)) |>
  mutate(tipo = fct(tipo, c("S2-Sen2Cor", "S2-ACOLITE", "S2-HLS"))) |>
  ggplot(aes(
    banda,
    reflect,
    fill = lado,
    color = lado,
    shape = tipo,
    group = interaction(tipo, lado)
  )) +
  geom_line() +
  geom_point(color = "black", alpha = .6, stroke = .3) +
  scale_y_continuous(labels = f_cero) +
  scale_fill_manual(values = s2_colores) +
  scale_color_manual(values = s2_colores) +
  scale_shape_manual(values = s2_formas) +
  coord_cartesian(ylim = c(0, .25), xlim = c(.75, 11.25), expand = FALSE) +
  labs(
    color = "Paraná River shore",
    fill = "Paraná River shore",
    shape = "Product",
    x = "S2-MSI Sprectral band",
    y = "ρ<sub>w</sub>"
  ) +
  guides(
    color = guide_legend(
      override.aes = list(shape = NA, alpha = 1, linewidth = 1)
    ),
    shape = guide_legend(override.aes = list(size = 1, alpha = 1, stroke = .3))
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 5) +
  theme(aspect.ratio = 1) +
  theme_sub_axis_left(
    title = element_markdown(angle = 0, vjust = .5),
    text = element_text(margin = margin(r = 1), vjust = .2)
  ) +
  theme_sub_panel(
    grid.major = element_line(linewidth = .25, color = "lightgrey"),
    background = element_blank(),
    border = element_rect(color = "black", linewidth = .4)
  ) +
  theme_sub_axis(
    ticks = element_blank(),
    text = element_markdown(color = "black")
  ) +
  theme_sub_axis_bottom(title = element_markdown()) +
  theme_sub_plot(
    background = element_blank(),
    margin = margin_auto(1)
  ) +
  theme_sub_strip(
    background = element_blank(),
    text = element_markdown(margin = margin_auto(1), vjust = 0)
  ) +
  theme_sub_legend(
    text = element_markdown(margin = margin(l = 2), size = 6),
    title = element_text(size = 6),
    position = "right",
    key = element_blank(),
    key.width = unit(10, "pt"),
    key.height = unit(10, "pt"),
    background = element_blank(),
    key.spacing.y = unit(.2, "pt"),
    justification.right = "top",
    box.spacing = unit(0, "mm")
  )

ggplot2::ggsave(
  plot = g,
  filename = "fig/firma_espectral_x_lado.pdf",
  width = 1500,
  height = 1100,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/firma_espectral_x_lado.pdf")
