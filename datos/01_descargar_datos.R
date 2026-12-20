library(tidyverse)
library(mapSpain)

url_ine_pob <- "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/56945.csv"

read_csv2(url_ine_pob, na = "..") %>%
  janitor::clean_names() %>%
  mutate(year = as.numeric(str_extract(periodo, "\\d{4}")),
         edad = parse_number(edad_simple)) %>%
  filter(str_detect(periodo, "enero"), year >= 2002, sexo == "Total",
         edad_simple == "Todas las edades" | (edad >= 65 & edad_simple != "85 y más años")) %>%
  mutate(grupo = if_else(edad_simple == "Todas las edades", "pob_total", "pob_65")) %>%
  group_by(provincias, year, grupo) %>%
  summarise(poblacion = sum(total)) %>%
  ungroup() %>%
  pivot_wider(names_from = grupo, values_from = poblacion)%>%
  write_csv("./datos/ine_poblacion.csv")

esp_get_prov(moveCAN = FALSE, epsg = 4326) %>%
  select(cpro, geometry) %>%
  write_rds("./datos/geometrias_provincias.rds")
