library(tidyverse)
library(ggtext)

f_cero <- function(x) if_else(x == 0, "0", as.character(x))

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
  "B12",
  "NDTI"
)

# datos espectrales (S2-MSI, ACOLITE, HLS)
d_gis <- read_csv("datos/jstars_reflect_comb.csv", show_col_types = FALSE)

# datos ACOLITE
d_acolite <- read_csv(
  "datos/base_de_datos_gis_acolite.csv",
  show_col_types = FALSE
)

# datos LABORATORIO
d_lab <- read_csv("datos/base_de_datos_lab.csv", show_col_types = FALSE) |>
  filter(param == "turb") |>
  rename(turb = valor) |>
  select(-param)

# datos TURBIDEZ
d_turb <- inner_join(
  d_acolite,
  d_lab,
  by = join_by(longitud, latitud, fecha),
  relationship = "many-to-many"
) |>
  arrange(longitud, latitud) |>
  mutate(id = row_number(), .by = c(fecha, banda)) |>
  select(fecha, id, turb) |>
  distinct()

# DATOS finanles
d <- inner_join(
  d_gis,
  d_turb,
  by = join_by(id, fecha),
  relationship = "many-to-many"
) |>
  pivot_wider(
    names_from = c(banda),
    values_from = starts_with("reflect"),
    id_cols = c(fecha, id, turb)
  ) |>
  mutate(
    reflect_s2_ndti = (reflect_s2_B04 - reflect_s2_B03) /
      (reflect_s2_B04 + reflect_s2_B03),
    reflect_acolite_ndti = (reflect_acolite_B04 - reflect_acolite_B03) /
      (reflect_acolite_B04 + reflect_acolite_B03),
    reflect_hls_ndti = (reflect_hls_B04 - reflect_hls_B03) /
      (reflect_hls_B04 + reflect_hls_B03)
  ) |>
  pivot_longer(
    cols = starts_with("reflect"),
    values_to = "reflect",
    names_to = "tipo"
  ) |>
  mutate(banda = str_remove(tipo, ".*_.*_")) |>
  mutate(tipo = str_remove(tipo, "reflect_")) |>
  mutate(tipo = str_remove(tipo, paste0("_", banda)))

cor_lin <- d |>
  select(banda, tipo, reflect, turb) |>
  nest(.by = c(banda, tipo)) |>
  mutate(tipo = str_remove(tipo, "reflect_")) |>
  mutate(mod = map(data, ~ cor.test(.x$turb, .x$reflect))) |>
  mutate(
    r = map_dbl(mod, ~ broom::glance(.x)$estimate),
    pvalor = map_dbl(mod, ~ broom::glance(.x)$p.value)
  ) |>
  select(banda, tipo, r, pvalor) |>
  mutate(modelo = "lineal")

# cor_lin |>
#   mutate(r = format(round(r, 3), nsmall = 3)) |>
#   mutate(r = if_else(pvalor < .05, paste0(r, "*"), r)) |>
#   select(-c(pvalor, modelo)) |>
#   pivot_wider(names_from = tipo, values_from = r) |>
#   knitr::kable(caption = "lineal")

cor_log <- d |>
  select(banda, tipo, reflect, turb) |>
  filter(reflect > 0) |>
  nest(.by = c(banda, tipo)) |>
  mutate(tipo = str_remove(tipo, "reflect_")) |>
  mutate(mod = map(data, ~ cor.test(log(.x$turb), log(.x$reflect)))) |>
  mutate(
    r = map_dbl(mod, ~ broom::glance(.x)$estimate),
    pvalor = map_dbl(mod, ~ broom::glance(.x)$p.value)
  ) |>
  select(banda, tipo, r, pvalor) |>
  mutate(modelo = "logaritmo")

# cor_log |>
#   mutate(r = format(round(r, 3), nsmall = 3)) |>
#   mutate(r = if_else(pvalor < .05, paste0(r, "*"), r)) |>
#   select(-c(pvalor, modelo)) |>
#   pivot_wider(names_from = tipo, values_from = r) |>
#   knitr::kable(caption = "logaritmo")

d_corr <- bind_rows(cor_lin, cor_log) |>
  mutate(banda = toupper(banda)) |>
  mutate(banda = fct(banda, banda_orden)) |>
  mutate(banda = fct_rev(banda)) |>
  mutate(
    tipo = factor(
      tipo,
      levels = c(
        "s2",
        "acolite",
        "hls"
      ),
      labels = c("Sen2Cor", "ACOLITE", "HLS")
    )
  ) |>
  mutate(estrella = if_else(pvalor < .05, "\\*", "")) |>
  mutate(
    modelo = if_else(modelo == "lineal", "r<sub>lin</sub>", "r<sub>log</sub>")
  )

ejes_y <- list(
  scale_y_discrete(labels = NULL),
  scale_y_discrete()
)

top_3 <- slice_max(d_corr, order_by = r, n = 3, by = c(modelo, tipo))

rr <- tibble(
  x = c(1, 2, 2, 1)
)

g <- ggplot(d_corr, aes(tipo, banda, fill = r)) +
  geom_tile(color = "white", linewidth = .5) +
  geom_tile(
    data = top_3,
    width = .9,
    height = .9,
    linewidth = .2,
    color = "black",
    fill = NA,
    linetype = "22"
  ) +
  geom_richtext(
    aes(label = estrella),
    nudge_x = .32,
    nudge_y = .15,
    size = 3,
    fill = NA,
    label.color = NA,
    family = "mono"
  ) +
  scale_fill_gradientn(
    colours = c("#1e466e", "grey90", "#ffd06e", "#e76254"),
    limits = range(d_corr$r),
    breaks = seq(-.4, 1, .2),
    labels = f_cero
  ) +
  facet_wrap(vars(modelo), nrow = 1, axes = "all", scales = "free") +
  ggh4x::facetted_pos_scales(y = ejes_y) +
  labs(x = NULL, y = NULL, fill = "Correlation<br>coefficient (*r*)") +
  ggthemes::theme_few(base_family = "serif", base_size = 6) +
  theme_sub_plot(margin = margin(l = 4), background = element_blank()) +
  theme_sub_legend(
    position = "bottom",
    background = element_blank(),
    margin = margin(r = 7),
    key.width = unit(16, "pt"),
    key.height = unit(5, "pt"),
    title = element_markdown(margin = margin(b = 5, r = 4, l = 2))
  ) +
  theme_sub_panel(
    spacing.x = unit(0, "pt"),
    border = element_blank(),
    background = element_blank()
  ) +
  theme_sub_axis(
    ticks = element_blank(),
    text = element_text(color = "black", margin = margin())
  ) +
  theme_sub_axis_bottom(
    text = element_text(hjust = c(.8, .5, 0))
  ) +
  theme_sub_axis_left(text = element_text(hjust = .5, margin = margin())) +
  theme_sub_strip(
    text = element_markdown(margin = margin(b = 1)),
    background = element_blank()
  )

ggsave(
  plot = g,
  filename = "fig/correlacion_bandas.pdf",
  width = 1000,
  height = 2000,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/correlacion_bandas.pdf")

slice_max(d_corr, order_by = r, n = 10) |>
  select(banda, tipo, modelo, r) |>
  mutate(modelo = str_remove(modelo, "r<sub>")) |>
  mutate(modelo = str_remove(modelo, "</sub>")) |>
  mutate(r = round(r, 3)) |>
  # gt::gt()
  knitr::kable()

# |banda |tipo    |modelo |     r|
# |:-----|:-------|:------|-----:|
# |B05   |ACOLITE |lin    | 0.837|
# |B06   |ACOLITE |lin    | 0.809|
# |B07   |ACOLITE |lin    | 0.802|
# |B08   |ACOLITE |lin    | 0.802|
# |NDTI  |HLS     |lin    | 0.788|
# |B05   |Sen2Cor |lin    | 0.788|
# |B04   |ACOLITE |lin    | 0.781|
# |NDTI  |HLS     |log    | 0.775|
# |B05   |ACOLITE |log    | 0.766|
# |NDTI  |Sen2Cor |log    | 0.760|
