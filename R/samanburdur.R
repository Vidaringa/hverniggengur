# Býr til samanburdur.html: núverandi ríkisstjórn borin saman við fyrri stjórnir.
# Keyrt úr rót verkefnisins, á eftir R/uppfaera_gogn.R:
#   Rscript R/samanburdur.R

library(tidyverse)
library(jsonlite)

hagstofa <- function(id, ...) {
  read_delim(
    paste0("https://px.hagstofa.is:443/pxis/sq/", id),
    delim = ";", na = "..", show_col_types = FALSE, ...
  )
}
man <- function(x) make_date(str_sub(x, 1, 4), str_sub(x, 6, 7))
arsfj <- function(x) make_date(str_sub(x, 1, 4), 3 * as.integer(str_sub(x, 6, 6)) - 2)

# Ríkisstjórnir ----
# Samfellt samstarf sömu flokka er ein stjórn, þótt skipt sé um forsætisráðherra.
# Sigurður Ingi (2016) sat með Sjálfstæðisflokki og Framsókn og fellur því undir stjórnina frá 2013.
stjornir <- tribble(
  ~id,    ~upphaf,      ~flokkar,                                      ~radherrar,
  "DO95", "1995-04-01", "Sjálfstæðisflokkur, Framsókn",                "Davíð, Halldór, Geir",
  "GH07", "2007-05-01", "Sjálfstæðisflokkur, Samfylkingin",            "Geir",
  "JS09", "2009-02-01", "Samfylkingin, Vinstri græn",                  "Jóhanna",
  "SD13", "2013-05-01", "Sjálfstæðisflokkur, Framsókn",                "Sigmundur Davíð, Sigurður Ingi",
  "BB17", "2017-01-01", "Sjálfstæðisflokkur, Viðreisn, Björt framtíð", "Bjarni",
  "KJ17", "2017-11-01", "Sjálfstæðisflokkur, Framsókn, Vinstri græn",  "Katrín, Bjarni",
  "KF24", "2024-12-01", "Samfylkingin, Viðreisn, Flokkur fólksins",    "Kristrún"
) |>
  mutate(upphaf = as.Date(upphaf), lok = lead(upphaf) - 1)

# Gögn ----
vnv <- hagstofa("d37f3711-20e0-47ef-924b-8691f3cb6f11") |>
  set_names("date", "value", "an_husnaedis") |>
  transmute(date = man(date), value)

vinna <- read_csv2("data/vinnumarkadur.csv", show_col_types = FALSE) |> mutate(date = man(date))
atvinnuleysi <- vinna |> transmute(date, value = 100 * atvinnulausir / vinnuafl)
starfandi <- vinna |> transmute(date, value = 100 * starfandi / mannfjoldi)

vextir <- read_delim("data/meginvextir.csv", delim = ";", show_col_types = FALSE,
                     locale = locale(decimal_mark = ",", grouping_mark = ".")) |>
  set_names("date", "value") |>
  mutate(date = dmy(date)) |>
  arrange(date) |>
  group_by(date = floor_date(date, "month")) |>
  summarise(value = last(value))     # staða í lok mánaðar

vnv_q <- vnv |>
  group_by(date = floor_date(date, "quarter")) |>
  filter(n() == 3) |>
  summarise(vnv = mean(value))

medaltal4 <- function(x) (x + lag(x) + lag(x, 2) + lag(x, 3)) / 4

kaupmattur <- hagstofa("7c5a4053-f8fd-4549-8bdc-ccbdcc97a9f3") |>
  set_names("date", "tekjur") |>
  mutate(date = arsfj(date), tekjur = as.numeric(tekjur)) |>
  drop_na() |>
  inner_join(vnv_q, by = "date") |>
  transmute(date, value = medaltal4(tekjur / vnv)) |>
  drop_na()

# Mannfjöldi 1. janúar, línulega brúaður; eftir síðustu tölu er síðasta ársfjölgun framlengd
ibuar <- hagstofa("2642478f-0f2f-4162-a5fd-14813651e01d") |> set_names("ar", "n") |> mutate(ar = as.numeric(ar))
ibuar <- add_row(ibuar, ar = max(ibuar$ar) + 1, n = 2 * last(ibuar$n) - nth(ibuar$n, -2))

vlf <- hagstofa("9848ed8b-4a87-4b3b-9e91-2d2ba1ca4afa") |>
  select(1, 3) |>
  set_names("date", "vlf") |>
  mutate(date = arsfj(date), n = approx(ibuar$ar, ibuar$n, year(date) + (month(date) + 0.5) / 12)$y) |>
  transmute(date, value = medaltal4(vlf / n)) |>
  drop_na()

# Breyting frá upphafi ----
hamark <- 48   # eitt kjörtímabil

radir <- list(
  verdlag      = list(gogn = vnv,          hlutfall = TRUE),
  vextir       = list(gogn = vextir,       hlutfall = FALSE),
  atvinnuleysi = list(gogn = atvinnuleysi, hlutfall = FALSE),
  starfandi    = list(gogn = starfandi,    hlutfall = FALSE),
  kaupmattur   = list(gogn = kaupmattur,   hlutfall = TRUE),
  vlf          = list(gogn = vlf,          hlutfall = TRUE)
)

breyting <- imap_dfr(radir, function(r, nafn) {
  eining <- if (nafn %in% c("kaupmattur", "vlf")) "quarter" else "month"
  pmap_dfr(stjornir, function(id, upphaf, lok, ...) {
    byrjun <- floor_date(upphaf, eining)
    # Tímabilið sem næsta stjórn tekur við telst til hennar
    endir <- floor_date(lok + 1, eining)
    d <- r$gogn |> filter(date >= byrjun, is.na(endir) | date < endir)
    # Stjórn er sleppt ef röðin nær ekki aftur að upphafi hennar
    if (nrow(d) == 0 || min(d$date) != byrjun) return(NULL)
    d |> transmute(
      rod = nafn, id,
      m = interval(byrjun, date) %/% months(1),
      stig = value,
      d = if (r$hlutfall) 100 * (value / first(value) - 1) else value - first(value)
    )
  })
}) |>
  filter(m <= hamark)

stopifnot(all(names(radir) %in% breyting$rod[breyting$id == "KF24"]))

sidast <- imap(radir, ~ format(max(.x$gogn$date)))
gogn <- list(
  stjornir = stjornir |> mutate(across(c(upphaf, lok), as.character)),
  sidast = sidast,
  radir = breyting |> mutate(d = round(d, 3), stig = round(stig, 3)) |>
    group_by(rod) |> group_split() |>
    (\(x) set_names(x, map_chr(x, ~ .x$rod[1])))() |>
    map(\(x) split(select(x, m, d, stig), x$id) |> map(as.list))
)

sidumot <- read_file("R/samanburdur_mot.html")
json <- toJSON(gogn, auto_unbox = TRUE, na = "null", digits = 6)
write_file(str_replace(sidumot, fixed("/*GOGN*/null"), str_replace_all(json, fixed("\\"), "\\\\")), "samanburdur.html")

# Yfirlit á skjá: staða hverrar stjórnar á sama tíma og sú núverandi er nú
nu <- breyting |> filter(id == "KF24") |> group_by(rod) |> summarise(nu_m = max(m))
breyting |> inner_join(nu, by = "rod") |> filter(m == nu_m) |>
  transmute(rod, m, id, d = round(d, 2)) |> pivot_wider(names_from = id, values_from = d) |> print(width = 200)
print(unlist(sidast))
print(breyting |> filter(id == "KF24") |> group_by(rod) |> summarise(fyrst = first(stig), sidast = last(stig), haest = max(d), laegst = min(d)))
