sum(airbnb_mca$price)
library(ggplot2)
listings = airbnb_mca

listings

listings$price
listings$room_type
listings$host_name

names(listings)

head(listings[["price"]])
sum(listings[["price"]])

precios <- listings[["price"]]
summary(precios[is.finite(precios)])

library(dplyr)

listings |>
  count(host_name, room_type, name = "num_listings", sort = TRUE)

listings |>
  count(host_name, name = "num_listings", sort = TRUE)

listings |>
  count(host_id, host_name, room_type,
        name = "num_listings", sort = TRUE)



#############
########1
pregunta1 = summary(precios[is.finite(precios)])
pregunta1
########2
tipos <- listings |>
  count(room_type, name = "anuncios", sort = TRUE) |>
  mutate(porcentaje = round(100 * anuncios / sum(anuncios), 1))

View(tipos)
########3
hosts <- listings |>
  filter(!is.na(host_id)) |>
  count(host_id, name = "anuncios", sort = TRUE) |>
  mutate(
    porcentaje = 100 * anuncios / sum(anuncios),
    porcentaje_acumulado = cumsum(porcentaje)
  )

View(hosts)

# Porcentaje de anuncios que concentran los 10 mayores anfitriones
hosts |>
  slice_head(n = 10) |>
  summarise(porcentaje_top10 = sum(porcentaje))


hosts <- listings |>
  filter(!is.na(host_name), trimws(host_name) != "") |>
  count(host_name, name = "anuncios", sort = TRUE) |>
  mutate(
    porcentaje = 100 * anuncios / sum(anuncios),
    porcentaje_acumulado = cumsum(porcentaje)
  )

View(hosts)

# Porcentaje de anuncios de los 10 nombres más frecuentes
hosts |>
  slice_head(n = 10) |>
  summarise(porcentaje_top10 = sum(porcentaje))






