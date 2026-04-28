# paquetes ---------------------------------------------------------------

library(tidyverse)
library(terra)

# datos ------------------------------------------------------------------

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

d_B05 <- d |>
  filter(tipo %in% c("s2", "acolite") & banda == "B05") |>
  pivot_wider(
    names_from = tipo,
    values_from = reflect
  )

# modelos ----------------------------------------------------------------

M <- lm(acolite ~ s2, data = d_B05)

ordenada <- broom::tidy(M)$estimate[1]
pendiente <- broom::tidy(M)$estimate[2]

ggplot(d_B05, aes(s2, acolite)) +
  geom_point(size = 4, alpha = .5) +
  geom_abline(linetype = 2) +
  annotate(
    geom = "text",
    x = .2,
    y = .22,
    label = "y = x",
    angle = 45,
    size = 5
  ) +
  geom_abline(slope = pendiente, intercept = ordenada, color = "red") +
  coord_equal(xlim = c(0, .5), ylim = c(0, .5)) +
  ggthemes::theme_few()

# rásters ----------------------------------------------------------------

l2 <- list.files("gee/", full.names = TRUE)
l <- l2[!str_detect(l2, "XXX")]
fechas <- basename(l) |>
  stringr::str_sub(1, 8) |>
  lubridate::ymd()
r <- purrr::map(l, terra::rast)
r <- setNames(r, gsub("-", "", fechas))
r <- terra::rast(r)

r3x3 <- focal(r, w = 3, fun = "mean")

# puntos E y O
p <- data.frame(
  x = c(315318.1, 316334.9),
  y = c(6960605.7, 6959674.7),
  lado = c("W", "E")
) |>
  terra::vect(geom = c("x", "y"), crs = "EPSG:32721")

modelo_turb <- readRDS("datos/jstars_modelo.rds")

ordenada_turb <- broom::tidy(modelo_turb)$estimate[1]
pendiente_turb <- broom::tidy(modelo_turb)$estimate[2]

d_turb <- terra::extract(r3x3, p, bind = TRUE) |>
  as_tibble() |>
  pivot_longer(cols = -lado, names_to = "fecha", values_to = "s2") |>
  mutate(fecha = ymd(str_remove(fecha, "X")), s2 = s2 / 1e4) |>
  mutate(acolite = ordenada + pendiente * s2) |>
  mutate(turb = exp(ordenada_turb + pendiente_turb * log(s2))) |>
  drop_na() #|>
# mutate(lado = if_else(lado == "O", "W", lado))

write_csv(d_turb, "datos/jstars_gee_acolite.csv")
d_turb <- read_csv("datos/jstars_gee_acolite.csv", show_col_types = FALSE)

x_min <- min(d_turb$fecha) - months(1)
x_max <- max(d_turb$fecha) + months(1)

ll <- list.files("recortes_acolite/") |>
  basename() |>
  sub(".tif", "", x = _) |>
  ymd() |>
  unique()

g <- ggplot(d_turb, aes(fecha, turb, group = lado, color = lado)) +
  geom_point(fill = "white", size = .6, shape = 19, alpha = .4) +
  tidyquant::geom_ma(
    n = 10,
    ma_fun = SMA,
    linetype = 1,
    linewidth = .5,
    alpha = 1
  ) +
  scale_x_date(
    date_breaks = "4 month",
    labels = \(X) {
      scales::label_date_short(
        format = c("%Y", "%m", "%d", "%H:%M"),
        sep = "\n"
      )(X) |>
        sub("0", "", x = _)
    },
    limits = c(x_min, x_max),
    expand = c(0, 0)
  ) +
  scale_y_continuous(limits = c(0, 250), expand = c(0, 0)) +
  scale_color_manual(
    values = c(W = "#fdb863", E = "#b2abd2")
  ) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = "Estimated turbidity (NTU)", color = NULL) +
  guides(
    color = guide_legend(
      override.aes = list(linewidth = .7, size = 1, stroke = 1, alpha = 1)
    )
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 9) +
  theme_sub_panel(grid.major = element_line(linewidth = .1, color = "grey")) +
  theme_sub_axis(
    ticks = element_blank(),
    text = element_text(color = "black")
  ) +
  theme_sub_plot(margin = margin(r = 7, l = 1, t = 2, b = .5)) +
  theme_sub_legend(
    position = "inside",
    position.inside = c(0, 1),
    justification.inside = c(0, 1),
    background = element_blank(),
    key.spacing.y = unit(2, "pt"),
    key = element_blank(),
    key.width = unit(20, "pt"),
    key.height = unit(5, "pt")
  )

ggsave(
  plot = g,
  filename = "fig/jstars_timeseries.pdf",
  width = 2000,
  height = 1500,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/jstars_timeseries.pdf")

# descomposición temporal ------------------------------------------------

d_turb_ts <- d_turb |>
  mutate(año = year(fecha), mes = month(fecha)) |>
  reframe(turb = median(turb, na.rm = TRUE), .by = c(año, mes))

start_month <- slice_min(d_turb_ts, order_by = año, n = 1) |>
  slice_min(order_by = mes, n = 1) |>
  pull(mes)

start_year <- min(d_turb_ts$año)

end_month <- slice_max(d_turb_ts, order_by = año, n = 1) |>
  slice_max(order_by = mes, n = 1) |>
  pull(mes)

end_year <- max(d_turb_ts$año)

serie <- ts(
  d_turb_ts$turb,
  start = c(start_year, start_month),
  end = c(end_year, end_month),
  frequency = 12
)

serie_res <- decompose(serie, type = "additive")

# plot(serie)
# fit <- stl(serie, s.window = "periodic")
# lines(forecast::trendcycle(fit), col = "red")

# trend ------------------------------------------------------------------

# g_timeseries <- forecast::autoplot(serie_res)

g_trend <- forecast::autoplot(serie_res$trend) +
  geom_line(linewidth = .4, linejoin = "round", lineend = "round") +
  scale_x_continuous(breaks = scales::breaks_width(1)) +
  labs(
    x = NULL,
    y = "Estimated turbidity (NTU)",
    title = NULL
    # title = "Turbidity trend component"
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 9) +
  theme_sub_axis(
    ticks = element_blank(),
    text = element_text(color = "black")
  ) +
  theme_sub_panel(
    grid.major = element_line(linewidth = .1),
    background = element_blank()
  ) +
  theme_sub_plot(background = element_blank(), margin = margin())

ggsave(
  plot = g_trend,
  filename = "fig/jstars_time_trend.pdf",
  width = 2000,
  height = 1100,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/jstars_time_trend.pdf")

# seasonality ------------------------------------------------------------

g_seaonality <- forecast::autoplot(serie_res$seasonal) +
  geom_line(linewidth = .4, linejoin = "round", lineend = "round") +
  scale_x_continuous(breaks = scales::breaks_width(1)) +
  labs(
    x = NULL,
    y = "Estimated turbidity (NTU)",
    title = NULL
    # title = "Turbidity seasonal component"
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 9) +
  theme_sub_axis(
    ticks = element_blank(),
    text = element_text(color = "black")
  ) +
  theme_sub_panel(
    grid.major = element_line(linewidth = .1),
    background = element_blank()
  ) +
  theme_sub_plot(background = element_blank(), margin = margin())

ggsave(
  plot = g_seaonality,
  filename = "fig/jstars_time_seasonality.pdf",
  width = 2000,
  height = 1100,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/jstars_time_seasonality.pdf")

forecast::autoplot(decompose(serie, type = "additive"))
forecast::autoplot(decompose(serie, type = "multiplicative"))
stl(serie, s.window = "periodic") |> forecast::autoplot()

# deaths.model <- forecast::auto.arima(
#   serie,
#   xreg = forecast::fourier(serie, K = 5),
#   seasonal = FALSE
# )
# deaths.fcast <- forecast::forecast(
#   deaths.model,
#   xreg = forecast::fourier(serie, K = 5, h = 36)
# )
# forecast::autoplot(deaths.fcast) + xlab("Year")

x <- seq(0, 50, by = 0.05)
y <- sin(x)

plot(x, y)
lines(c(6.4, 6.4), c(-1, 1))
lines(c(12.8, 12.8), c(-1, 1))

calcPeriod <- function(x, y) {
  incr <- x[2] - x[1]
  tmp <- spectrum(y, plot = FALSE)
  p <- (1 / tmp$freq * incr)[which.max(tmp$spec)] # max of spectrum
  p
}

calcPeriod(x, y) # equals 6.4
calcPeriod(1:nrow(d_turb_ts), d_turb_ts$turb)
