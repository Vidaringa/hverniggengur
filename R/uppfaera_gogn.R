# Uppfærir gögnin sem geymd eru í data/. Keyrt úr rót verkefnisins:
#   Rscript R/uppfaera_gogn.R
#
# - data/meginvextir.csv:   nýjum dögum bætt við úr tímaraðagrunni Seðlabankans (röð 75)
# - data/vinnumarkadur.csv: leitni úr vinnumarkaðsrannsókn Hagstofunnar (VIN00003).
#   Kemur í stað vistuðu fyrirspurnarinnar 8b9531d3-... sem skilar nú 404.

library(tidyverse)
library(httr)
library(jsonlite)
library(xml2)

# Meginvextir ----

vaxta_skra <- "data/meginvextir.csv"
linur <- read_lines(vaxta_skra)
linur <- linur[linur != ""]
sidasti_dagur <- dmy(str_extract(last(linur), "^[^;]+"))

svar <- GET(
  "https://www.sedlabanki.is/xmltimeseries/Default.aspx",
  query = list(
    DagsFra = format(sidasti_dagur + 1),
    DagsTil = format(Sys.Date()),
    TimeSeriesID = 75,
    Type = "xml"
  )
)
stop_for_status(svar)
faerslur <- read_xml(content(svar, "raw")) |> xml_find_all(".//TimeSeries[@ID='75']//Entry")

nyir_vextir <- tibble(
  date = mdy(str_extract(xml_text(xml_find_first(faerslur, "Date")), "^\\S+")),
  vextir = as.numeric(xml_text(xml_find_first(faerslur, "Value")))
) |>
  filter(date > sidasti_dagur) |>
  arrange(date)

nyjar_linur <- sprintf(
  "%s;%s", format(nyir_vextir$date, "%d.%m.%Y"),
  str_replace(sprintf("%.2f", nyir_vextir$vextir), fixed("."), ",")
)
# BOM haldið svo Excel lesi íslenska stafi rétt
linur[1] <- paste0("\ufeff", str_remove(linur[1], "^\ufeff"))
write_lines(c(linur, nyjar_linur), vaxta_skra, sep = "\r\n")
message("Meginvextir: ", nrow(nyir_vextir), " nýir dagar")

# Vinnumarkaður ----

svar <- POST(
  paste0(
    "https://px.hagstofa.is/pxis/api/v1/is/Samfelag/vinnumarkadur/",
    "vinnumarkadsrannsokn/1_manadartolur/VIN00003.px"
  ),
  body = list(
    query = list(
      list(code = "Kyn/aldur", selection = list(filter = "item", values = list("0"))),
      # 0 = Mannfjöldi, 1 = Vinnuafl, 3 = Atvinnulausir, 4 = Starfandi
      list(code = "Eining", selection = list(filter = "item", values = list("0", "1", "3", "4")))
    ),
    response = list(format = "json")
  ),
  encode = "json"
)
stop_for_status(svar)
gogn <- fromJSON(content(svar, "text", encoding = "UTF-8"), simplifyVector = FALSE)$data

vinnumarkadur <- tibble(
  date = map_chr(gogn, ~ .x$key[[1]]),
  eining = map_chr(gogn, ~ .x$key[[3]]),
  value = map_dbl(gogn, ~ as.numeric(.x$values[[1]]))
) |>
  mutate(eining = recode(eining, "0" = "mannfjoldi", "1" = "vinnuafl", "3" = "atvinnulausir", "4" = "starfandi")) |>
  pivot_wider(names_from = eining, values_from = value) |>
  arrange(date)

stopifnot(nrow(vinnumarkadur) > 200, !anyNA(vinnumarkadur))
write_csv2(vinnumarkadur, "data/vinnumarkadur.csv")
message("Vinnumarkaður: til og með ", last(vinnumarkadur$date))
