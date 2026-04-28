library(tidyverse)
library(ggtext)
# library(showtext)

# font_add(
#   family = "jet",
#   regular = "./fuentes/JetBrainsMonoNLNerdFontMono-Regular.ttf"
# )

# showtext_auto()
# showtext_opts(dpi = 300)

parametros_lab <- c("ph", "cond", "sol_sus", "secchi", "turb")
parametros_etq <- c(
  "pH",
  "Conductivity",
  "Suspended\nsolids",
  "Secchi disk\ndepth",
  "Turbidity"
)

f_cero <- function(x) if_else(x == 0, "0", as.character(x))

d_lab <- read_csv("datos/jstars_datos_lab.csv", show_col_types = FALSE) |>
  filter(param %in% parametros_lab) |>
  mutate(
    param = factor(param, levels = parametros_lab, labels = parametros_etq)
  ) |>
  arrange(param)

d_tile <- d_lab |>
  pivot_wider(
    names_from = param,
    values_from = valor,
    values_fn = list
  ) |>
  select(-c(contains("hazemeter"), fecha, longitud, latitud)) |>
  unnest(everything()) |>
  corrr::correlate(
    method = "pearson",
    use = "pairwise.complete.obs",
    quiet = TRUE
  ) |>
  corrr::shave() |>
  pivot_longer(
    cols = -term,
    names_to = "param",
    values_to = "r"
  ) |>
  mutate(param = factor(param, levels = parametros_etq)) |>
  mutate(term = factor(term, levels = parametros_etq)) |>
  arrange(param) |>
  drop_na()

f_pvalor <- function(vec_a, vec_b) {
  cor.test(vec_a, vec_b)$p.value
}

d_pvalor <- d_lab |>
  pivot_wider(
    names_from = param,
    values_from = valor,
    values_fn = list
  ) |>
  select(-c(contains("hazemeter"), fecha, longitud, latitud)) |>
  unnest(everything()) |>
  corrr::colpair_map(f_pvalor) |>
  corrr::shave() |>
  pivot_longer(
    cols = -term,
    names_to = "param",
    values_to = "pvalor"
  ) |>
  mutate(param = factor(param, levels = parametros_etq)) |>
  mutate(term = factor(term, levels = parametros_etq)) |>
  arrange(param) |>
  drop_na()

d <- inner_join(d_tile, d_pvalor, by = join_by(term, param)) |>
  mutate(es_signif = if_else(pvalor < .05, "\\*", ""))

nudge <- .4

g <- ggplot(d, aes(fct_rev(term), param, fill = r)) +
  geom_tile(color = NA, width = .95, height = .95) +
  geom_richtext(
    aes(label = es_signif),
    nudge_x = .4,
    nudge_y = .3,
    color = "white",
    size = 5,
    fill = NA,
    label.color = NA,
    family = "mono"
  ) +
  scale_fill_gradientn(
    colours = c("#1e466e", "grey90", "#ffd06e", "#e76254"),
    limits = range(d$r),
    breaks = seq(-.5, 1, .25),
    labels = f_cero
  ) +
  labs(x = NULL, y = NULL, fill = "Correlation<br>coefficient (*r*)") +
  coord_equal(expand = FALSE) +
  ggthemes::theme_few(base_family = "serif", base_size = 9) +
  theme_sub_axis(
    text = element_text(color = "black"),
    ticks = element_blank()
  ) +
  theme_sub_plot(margin = margin(t = 1, b = 1), background = element_blank()) +
  theme_sub_panel(background = element_blank(), border = element_blank()) +
  theme_sub_legend(
    position = "inside",
    position.inside = c(1, 1),
    justification.inside = c(1, 1),
    title = element_markdown(size = 7),
    text = element_text(size = 7),
    key.height = unit(15, "pt"),
    ticks = element_line(linewidth = .1, color = "white"),
    key.width = unit(10, "pt"),
    margin = margin_auto(1),
    background = element_rect(fill = "grey95", color = NA)
  )

ggsave(
  plot = g,
  filename = "fig/correlacion_lab.pdf",
  width = 2000,
  height = 1800,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/correlacion_lab.pdf")
