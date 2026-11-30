
# INIT -------------------------------------------------------------------------

library(wifo.base)
library(wifo.theme)
library(wifo.data)
library(STATcubeR)
library(tidyverse)
library(readxl)
library(broom)
library(readxl)

filter <- dplyr::filter

setwd("K:/Github/tariflohnmonitor/scripts/")
options(scipen = 99999)
names <- read_excel("K:/Github/tariflohnmonitor/scripts/names.xlsx")

months <- matrix(
  data = c(
    "01", "Jän",
    "01", "Jan",
    "02", "Feb",
    "03", "Mär",
    "03", "Mar",
    "04", "Apr",
    "05", "Mai",
    "05", "May",
    "06", "Jun",
    "07", "Jul",
    "08", "Aug",
    "09", "Sep",
    "10", "Okt",
    "10", "Oct",
    "11", "Nov",
    "12", "Dez",
    "12", "Dec"
  ),
  ncol = 2,
  byrow = TRUE
)

# TLWDS ------------------------------------------------------------------------

wds_series <- names |>
  filter(series == "Tariflohnindex 2006")
TLI <- NULL

for (i in 1:nrow(wds_series)) {
  temp <- wdGetWdsData(wds_series[i, 1], db = "wds")
  temp$Sparte <- wds_series[i, 2]
  names(temp) <- c("Monat", "Tariflohnindex", "Sparte")
  TLI <- rbind(TLI, temp)
}

TLI <- TLI |>
  map_df(rev)


# TLKV -------------------------------------------------------------------------

od_series <- names |>
  filter(names == "Tariflohnindex")
TLI_KV <- NULL

temp <- od_table("OGD_tli16kv_TLI_108")
temp <- temp$tabulate()

months <- as.tibble(months)
names(months) <- c("Monat", "Monat_ch")

for (i in 1:nrow(od_series)) {
  temp <- od_table(od_series[i, 1] |> pull())
  temp <- temp$tabulate()
  names(temp)[4] <- "Tariflohnindex"
  names(temp)[1] <- "Kollektivvertrag"
  temp <- temp |>
    filter(nchar(as.character(Zeitreihe))!=4) |>
    mutate(
      Zeitreihe = str_replace(as.character(Zeitreihe), fixed(" (prel.)"), ""),
      Jahr = paste0(
        "20",
        substr(
          Zeitreihe,
          nchar(as.character(Zeitreihe)) - 1,
          nchar(as.character(Zeitreihe)))
        ),
      Monat_ch = fct_recode(substr(Zeitreihe, 1, 3))
    ) |>
    left_join(months) |>
    mutate(
      Monat = paste0(Jahr, "-", Monat, "-01")
    ) |>
    select(Monat, Kollektivvertrag, `Soziale Stellung`, Tariflohnindex)
  temp$series <- od_series[i, 3] |> pull()
  TLI_KV <- rbind(TLI_KV, temp)
}

temp |>
  select(Kollektivvertrag, `Soziale Stellung`, series) |>
  distinct() -> distincts

distinct_2016 <- TLI_KV |>
  filter(series == "Tariflohnindex nach KV 2016") |>
  ungroup() |>
  distinct(Kollektivvertrag)

distinct_2006 <- TLI_KV |>
  filter(series == "Tariflohnindex nach KV 2006") |>
  ungroup() |>
  distinct(Kollektivvertrag)

KV_names <- read_excel("KV_names.xlsx")
FOO2010_2015 <- read_csv("FOO2010-2015.csv")

TLI_KV <- TLI_KV |>
  filter(Kollektivvertrag %in% KV_names$`Tariflohnindex nach KV 2006` | series == "Tariflohnindex nach KV 2016") |>
  filter(Kollektivvertrag %in% KV_names$`Tariflohnindex nach KV 2016` | series == "Tariflohnindex nach KV 2006") |>
  left_join(
    KV_names,
    by = c("Kollektivvertrag" = "Tariflohnindex nach KV 2006")
  ) |>
  mutate(Kollektivvertrag = ifelse(
    series == "Tariflohnindex nach KV 2006",
    `Tariflohnindex nach KV 2016`,
    Kollektivvertrag
  )) |>
  group_by(Monat, Kollektivvertrag, series) |>
  summarize(Tariflohnindex = mean(Tariflohnindex))

adj_factor <- TLI_KV |>
  filter(startsWith(as.character(Monat), "2016")) |> 
  filter(series == "Tariflohnindex nach KV 2006") |>
  group_by(Kollektivvertrag) |>
  summarize(adj_factor = mean(Tariflohnindex))

TLI_KV <- TLI_KV |>
  left_join(adj_factor) |>
  mutate(Tariflohnindex = ifelse(
    series == "Tariflohnindex nach KV 2016",
    Tariflohnindex * adj_factor / 100,
    Tariflohnindex
  )) |>
  mutate(Monat = as.Date(Monat)) |>
  filter(series == "Tariflohnindex nach KV 2016" | Monat < "2017-01-01") |>
  mutate(Sparte = Kollektivvertrag) |>
  ungroup() |>
  select(-series, -Kollektivvertrag, -adj_factor)


# TLWKO ------------------------------------------------------------------------

od_series <- names |>
  filter(names == "Tariflohnindex nach WKO")
TLI_WKO <- NULL

months <- as.tibble(months)
names(months) <- c("Monat", "Monat_ch")

# checks
# temp <- od_table(od_series[i, 1] |> pull())
# temp <- temp$tabulate()
# names(temp)[4] <- "Tariflohnindex"
# names(temp)[1] <- "Sparte"
# check <- temp |> filter(Sparte == "Fachverband Druck")

for (i in 1:nrow(od_series)) {
  temp <- od_table(od_series[i, 1] |> pull())
  temp <- temp$tabulate()
  names(temp)[4] <- "Tariflohnindex"
  names(temp)[1] <- "Sparte"
  temp <- temp |>
    filter(nchar(as.character(Zeitreihe)) != 4) |>
    mutate(
      Zeitreihe = str_replace(as.character(Zeitreihe), fixed(" (prel.)"), ""),
      Jahr = paste0(
        "20",
        substr(
          Zeitreihe, nchar(as.character(Zeitreihe)) - 1,
          nchar(as.character(Zeitreihe))
        )
      ),
      Monat_ch = fct_recode(substr(Zeitreihe, 1,3))
    ) |>
    left_join(months) |>
    mutate(
      Monat = paste0(Jahr, "-", Monat, "-01")
    ) |>
    select(Monat, Sparte, `Soziale Stellung`, Tariflohnindex)
  temp$series <- od_series[i, 3] |> pull()
  TLI_WKO <- rbind(
    TLI_WKO,
    temp |>
      filter(`Soziale Stellung` == "Insgesamt")
  )
    #   filter(
    #     `Soziale Stellung` == "Insgesamt" | 
    #     (`Soziale Stellung` %in% c("Insgesamt", "Angestellte", "Arbeiter, Arbeiterinnen", "Öffentlich Bedienstete") & Sparte == "Insgesamt")
    #   ) |>
    #   mutate(Sparte = ifelse(
    #     `Soziale Stellung` %in% c("Angestellte", "Arbeiter, Arbeiterinnen", "Öffentlich Bedienstete"),
    #     paste(Sparte, `Soziale Stellung`, sep = " - "),
    #     Sparte
    #   ))
    # )
}

temp |>
  select(Sparte, `Soziale Stellung`, series) |>
  distinct() -> distincts

distinct_2016 <- TLI_WKO |>
  filter(series == "Tariflohnindex nach WKO 2016") |>
  ungroup() |>
  distinct(Sparte)

distinct_2006 <- TLI_WKO |>
  filter(series == "Tariflohnindex nach WKO 2006") |>
  ungroup() |>
  distinct(Sparte)

# write_excel_csv(distinct_2006, "WKO_raw_2006.csv")
# write_excel_csv(distinct_2016, "WKO_raw_2016.csv")

WKO_names <- read_excel("KV_names.xlsx", sheet = "WKO_names", trim_ws = FALSE)

TLI_WKO <- TLI_WKO |>
  filter(Sparte %in% WKO_names$`Tariflohnindex nach WKO 2006` | series == "Tariflohnindex nach WKO 2016") |>
  filter(Sparte %in% WKO_names$`Tariflohnindex nach WKO 2016` | series == "Tariflohnindex nach WKO 2006") |>
  left_join(WKO_names, by = c("Sparte" = "Tariflohnindex nach WKO 2006")) |>
  mutate(Sparte = ifelse(
    series == "Tariflohnindex nach WKO 2006",
    `Tariflohnindex nach WKO 2016`,
    Sparte
  )) |>
  group_by(Monat, Sparte, series) |>
  summarize(Tariflohnindex = mean(Tariflohnindex))

adj_factor <- TLI_WKO |>
  filter(startsWith(as.character(Monat), "2016")) |> # 2016
  filter(series == "Tariflohnindex nach WKO 2006") |>
  group_by(Sparte) |>
  summarize(adj_factor = mean(Tariflohnindex))

TLI_WKO <- TLI_WKO |>
  left_join(adj_factor) |>
  mutate(Tariflohnindex = ifelse(
    series == "Tariflohnindex nach WKO 2016",
    Tariflohnindex * adj_factor / 100,
    Tariflohnindex
  )) |>
  mutate(Monat = as.Date(Monat)) |>
  filter(series == "Tariflohnindex nach WKO 2016" | Monat < "2017-01-01") |>
  mutate(Sparte = Sparte) |>
  ungroup() |>
  select(-series, -adj_factor)


# TLÖFF ------------------------------------------------------------------------

od_series <- names |>
  filter(names == "Tariflohnindex nach Gruppen")
TLI_GRU <- NULL

months <- as.tibble(months)
names(months) <- c("Monat", "Monat_ch")

for (i in 1:nrow(od_series)) {
  temp <- od_table(od_series[i, 1] |> pull())
  temp <- temp$tabulate()
  names(temp)[4] <- "Tariflohnindex"
  names(temp)[1] <- "Sparte"
  temp <- temp |>
    filter(nchar(as.character(Zeitreihe))!=4) |>
    mutate(
      Zeitreihe = str_replace(as.character(Zeitreihe), fixed(" (prel.)"), ""),
      Jahr = paste0(
        "20",
        substr(
          Zeitreihe,
          nchar(as.character(Zeitreihe)) - 1,
          nchar(as.character(Zeitreihe)))
        ),
      Monat_ch = fct_recode(substr(Zeitreihe, 1, 3))
    ) |>
    left_join(months) |>
    mutate(
      Monat = paste0(Jahr, "-", Monat, "-01")
    ) |>
    select(Monat, Sparte, `Soziale Stellung`, Tariflohnindex) 
  temp$series <- od_series[i, 3] |> pull()
  TLI_GRU <- rbind(TLI_GRU, temp |> filter(`Soziale Stellung` == "Insgesamt"))
}

temp |>
  select(Sparte, `Soziale Stellung`, series) |>
  distinct() -> distincts

distinct_2016 <- TLI_GRU |>
  filter(series == "Tariflohnindex nach Gruppen 2016") |>
  ungroup() |>
  distinct(Sparte)

distinct_2006 <- TLI_GRU |>
  filter(series == "Tariflohnindex nach Gruppen 2006") |>
  ungroup() |>
  distinct(Sparte)

# write_excel_csv(distinct_2006, "Gruppen_raw_2006.csv")
# write_excel_csv(distinct_2016, "Gruppen_raw_2016.csv")

TLI_GRU <- TLI_GRU |>
  group_by(Monat, Sparte, series) |>
  summarize(Tariflohnindex = mean(Tariflohnindex))

adj_factor <- TLI_GRU |>
  filter(startsWith(as.character(Monat), "2016")) |> # 2016
  filter(series == "Tariflohnindex nach Gruppen 2006") |>
  group_by(Sparte) |>
  summarize(adj_factor = mean(Tariflohnindex))

TLI_GRU <- TLI_GRU |>
  left_join(adj_factor) |>
  mutate(Tariflohnindex = ifelse(
    series == "Tariflohnindex nach Gruppen 2016",
    Tariflohnindex * adj_factor / 100,
    Tariflohnindex
  )) |>
  mutate(Monat = as.Date(Monat)) |>
  filter(series == "Tariflohnindex nach Gruppen 2016" | Monat < "2017-01-01") |>
  mutate(Sparte = Sparte) |>
  ungroup() |>
  select(Monat, Tariflohnindex, Sparte) |>
  filter(Sparte != "Elektrizitätsversorgungsunternehmungen")

test <- TLI_GRU |> group_by(Sparte) |> count()

TLI_GRU <- TLI_GRU |>
  filter(Sparte %in% (test |> filter(n >199) |> select(Sparte) |> pull()))

TLI <- TLI_WKO |>
  add_row(TLI_KV) |>
  add_row(TLI_GRU)


# PROD --------------------------------------------------------------------

# Disabled for now: only "Gesamt (VGR-Daten; Alle Sektoren)" (see PVGR below) is used.
# l <- od_list()
#
# check_new <- l |> filter(str_detect(id ,"OGD_prod")) |> filter(startsWith(label, "Produkt"))
#
# od_series <- names |>
#   filter(
#     series %in% c(
#       "Produktivitätsindex 2010",
#       "Produktivitätsindex 2015",
#       "Produktivitätsindex 2021"
#     )
#   )
#
# PROD <- NULL
#
# for (i in 1:nrow(od_series)) {
#   temp <- od_table(od_series[i, 1] |> pull())
#   temp <- temp$tabulate()
#   temp <- gather(temp, "Sektor", "Produktivitätsindex", 2:ncol(temp))
#   names(temp) <- c("Monat", "Sektor", "Produktivitätsindex")
#   temp$Einheit <- od_series[i, 2] |> pull()
#   temp$series <- od_series[i, 3] |> pull()
#   PROD <- rbind(PROD, temp)
# }
#
# check_names_new <- PROD |> select(Sektor, series) |> distinct()
#
# PROD <- PROD |>
#   # filter(Sektor == "Productivity index per employed") |>
#   arrange(Monat, Einheit, Sektor) |>
#   mutate(
#     Sektor = ifelse(
#       Sektor %in% c(
#         "Productivity index per hour worked in total",
#         "Productivity index per employed"
#       ),
#       "Total",
#       Sektor
#     )
#   )
#
# adj_factor_2015 <- PROD |>
#   filter(startsWith(as.character(Monat), "2015")) |>
#   spread(key = series, value = Produktivitätsindex) |>
#   mutate(adj_factor = `Produktivitätsindex 2015`/`Produktivitätsindex 2010`) |>
#   group_by(Sektor, Einheit) |>
#   summarize(adj_factor_2015 = mean(adj_factor))
#
# adj_factor_2021 <- PROD |>
#   filter(startsWith(as.character(Monat), "2021")) |>
#   spread(key = series, value = Produktivitätsindex) |>
#   mutate(adj_factor = `Produktivitätsindex 2021`/`Produktivitätsindex 2015`) |>
#   group_by(Sektor, Einheit) |>
#   summarize(adj_factor_2021 = mean(adj_factor))
#
# PROD <- PROD |>
#   left_join(adj_factor_2015) |>
#   left_join(adj_factor_2021) |>
#   mutate(Produktivitätsindex = case_when(
#     series == "Produktivitätsindex 2015" ~ Produktivitätsindex / adj_factor_2015,
#     series == "Produktivitätsindex 2021" ~ Produktivitätsindex / adj_factor_2021 / adj_factor_2015,
#     TRUE ~ Produktivitätsindex
#   )) |>
#   filter(!(series == "Produktivitätsindex 2010" & Monat >= "2015-01-01")) |>
#   filter(!(series == "Produktivitätsindex 2015" & Monat >= "2021-01-01"))


# PVGR -------------------------------------------------------------------------

wds_series <- names |>
  filter(series %in% c("Produktivitätsindex VGR"))
PVGR <- NULL

for (i in 1:nrow(wds_series)) {
  temp <- wdGetWdsData(wds_series[i, 1], db = "wds")
  temp$Sparte <- wds_series[i,2]
  names(temp) <- c("Monat", "Produktivitätsindex", "Indikator")
  temp$series <- wds_series[i,3] |> pull()
  PVGR <- rbind(PVGR, temp)
}

PVGR <- PVGR |>
  mutate(Monat = as.Date(Monat)) |>
  filter(Monat > "2009-12-01")

# Monthly grid (previously taken from the OGD PROD months) so quarterly values are filled down.
# Extends to the last month of the latest quarter.
PVGR_months <- tibble(Monat = seq(
  min(PVGR$Monat),
  seq(max(PVGR$Monat), by = "month", length.out = 3)[3],
  by = "month"
))

PVGR <- PVGR |>
  spread(key = "Indikator", value = "Produktivitätsindex") |>
  full_join(PVGR_months, by = "Monat") |>
  mutate(
    `Produktivitätsindex je Erwerbstätigen` =`Bruttoinlandsprodukt, real - unbereinigt` / `Erwerbstätige (Beschäftigungsverhältnisse) Insgesamt - unbereinigt`,
    `Produktivitätsindex je geleisteter Arbeitsstunde` = `Bruttoinlandsprodukt, real - unbereinigt` / `Arbeitszeitvolumen Erwerbstätige Insgesamt - unbereinigt`
  ) |>
  select(
    Monat,
    `Produktivitätsindex je Erwerbstätigen`,
    `Produktivitätsindex je geleisteter Arbeitsstunde`,
    series
  ) |>
  arrange(Monat) |>
  fill(2:4, .direction = c("down")) |>
  gather(value = "Produktivitätsindex", key = "Einheit", 2:3) |>
  mutate(Sektor = "Gesamt (VGR-Daten; Alle Sektoren)")

# PROD <- PROD |>
#   select(-adj_factor_2015, -adj_factor_2021) |>
#   add_row(PVGR)
PROD <- PVGR


# INFL -------------------------------------------------------------------------

# Gesamtindex from WDS (VPI 2010, 2015 and 2020 chained below); the groups follow further down.
wds_series <- names |>
  filter(series %in% c(
    "VPI2010 Obergruppen",
    "VPI2015 Obergruppen",
    "VPI2020 Obergruppen"
    )) |>
  filter(str_detect(names, "Gesamtindex"))

VPI <- NULL

for (i in 1:nrow(wds_series)) {
  temp <- wdGetWdsData(wds_series[i, 1], db = "wds")
  temp$Sparte <- wds_series[i, 2]
  names(temp) <- c("Monat", "Verbraucherpreisindex", "Produktgruppe")
  temp$series <- wds_series[i, 3] |> pull()
  VPI <- rbind(VPI, temp)
}

VPI <- VPI |>
  mutate(Produktgruppe = str_replace(Produktgruppe, "VPI 2010 - ", "")) |>
  mutate(Produktgruppe = str_replace(Produktgruppe, "VPI 2015 - ", "")) |>
  mutate(Produktgruppe = str_replace(Produktgruppe, "VPI 2020 - ", ""))

adj_factor <- VPI |>
  filter(startsWith(as.character(Monat), "2021-01-01")) |> # 2016
  spread(key = series, value = Verbraucherpreisindex) |>
  mutate(adj_factor = `VPI2020 Obergruppen`/`VPI2015 Obergruppen`) |>
  group_by(Produktgruppe) |>
  summarize(adj_factor = mean(adj_factor))

VPI <- VPI |>
  left_join(adj_factor) |>
  mutate(Verbraucherpreisindex = ifelse(
    series == "VPI2015 Obergruppen",
    Verbraucherpreisindex * adj_factor,
    Verbraucherpreisindex
  )) |>
  mutate(Monat = as.Date(Monat)) |>
  filter(series == "VPI2020 Obergruppen" | Monat < "2021-01-01") |>
  filter(!(series == "VPI2020 Obergruppen" & Monat < "2021-01-01")) |>
  select(-adj_factor)

adj_factor <- VPI |>
  filter(startsWith(as.character(Monat), "2016-01-01")) |> # 2016
  spread(key = series, value = Verbraucherpreisindex) |>
  mutate(adj_factor = `VPI2015 Obergruppen` / `VPI2010 Obergruppen`) |>
  group_by(Produktgruppe) |>
  summarize(adj_factor = mean(adj_factor))

VPI <- VPI |>
  left_join(adj_factor) |>
  mutate(Verbraucherpreisindex = ifelse(
    series == "VPI2010 Obergruppen",
    Verbraucherpreisindex * adj_factor,
    Verbraucherpreisindex
  )) |>
  mutate(Monat = as.Date(Monat)) |>
  filter(series == "VPI2015 Obergruppen" | series == "VPI2020 Obergruppen" | Monat < "2016-01-01") |>
  filter(!(series == "VPI2015 Obergruppen" & Monat < "2016-01-01")) |>
  select(-series, -adj_factor) |>
  arrange(Monat)

test <- VPI |> filter(Produktgruppe == "Gesamtindex")

temp <- od_table("OGD_vpi20_VPI_2020_1")
temp <- temp$tabulate()

# Groups: since the VPI 2025 (COICOP 2018) the VPI 2020 groups in WDS end in December 2025.
# Statistik Austria keeps the VPI 2005 in COICOP 2018 up to date, so it serves as one officially
# chained series (2005 = 100) for the 13 COICOP 2018 main groups and actual rents.
vpi_groups <- tribble(
  ~code, ~Produktgruppe,
  "01",  "Nahrungsmittel und alkoholfreie Getränke",
  "02",  "Alkoholische Getränke, Tabakwaren und Drogen",
  "03",  "Bekleidung und Schuhe",
  "04",  "Wohnung, Wasser, Strom, Gas und andere Brennstoffe",
  "041", "Wohnungsmieten",
  "05",  "Einrichtungsgegenstände, Hausrat und deren Instandhaltung",
  "06",  "Gesundheit",
  "07",  "Verkehr",
  "08",  "Information und Kommunikation",
  "09",  "Freizeit, Sport und Kultur",
  "10",  "Bildung",
  "11",  "Gastronomie und Beherbergung",
  "12",  "Versicherungs- und Finanzdienstleistungen",
  "13",  "Andere Waren und Dienstleistungen"
)

temp <- od_table("OGD_vpi05c18_VPI_2005COICOP18_1", language = "de")$tabulate()
names(temp)[1:3] <- c("Zeitreihe", "Coicop", "Verbraucherpreisindex")

VPI_groups <- temp |>
  mutate(
    Zeitreihe = as.character(Zeitreihe), # e.g. "Jän.06", "Aug.26 (vorl.)"
    code = word(as.character(Coicop), 1),
    Monat_ch = substr(Zeitreihe, 1, 3),
    Jahr = paste0("20", substr(Zeitreihe, 5, 6))
  ) |>
  filter(Monat_ch != "Jah") |> # annual averages
  inner_join(vpi_groups, by = "code") |>
  left_join(months, by = "Monat_ch") |>
  mutate(Monat = as.Date(paste0(Jahr, "-", Monat, "-01"))) |>
  arrange(Monat, match(code, vpi_groups$code)) |> # dropdown order as in vpi_groups
  select(Monat, Verbraucherpreisindex, Produktgruppe)

VPI <- VPI |>
  bind_rows(VPI_groups) |>
  arrange(Monat)



# ADJU --------------------------------------------------------------------

PROD <- PROD |>
  filter(Monat > "2009-12-01") |>
  filter(!is.nan(Produktivitätsindex)) |>
  filter(Sektor %in% c(
    # "Total",
    "Gesamt (VGR-Daten; Alle Sektoren)"
    # "Intermediate goods <A>",
    # "Mining and quarrying <B>",
    # "Capital goods <B>",
    # "Manufacturing <C>",
    # "Electricity, gas, steam and air conditioning supply <D>",
    # "Energy <E>",
    # "Construction <F>"
  ))
  # mutate(Sektor = fct_recode(
  #   Sektor,
  #   "Produzierender Bereich (ÖNACE Abschnitte B-F)" = "Total",
  #   "Herstellung von Waren" = "Manufacturing <C>",
  #   # "Energieversorgung" = "Energy <E>",
  #   "Bau" = "Construction <F>",
  # ))

VPI <- VPI |>
  filter(Monat > "2009-12-01") |>
  mutate(Produktgruppe = fct_recode(
    Produktgruppe,
    "Gesamt" = "Gesamtindex"
  ))

TLI <- TLI |>
  filter(Monat > "2009-12-01") |>
  mutate(Sparte = factor(
    Sparte,
    levels = unique(c(
      WKO_names$`Tariflohnindex nach WKO 2016`,
      KV_names$`Tariflohnindex nach KV 2016`,
      as.character(TLI_GRU$Sparte)
    ))
  )) |>
  drop_na() |>
  arrange(Sparte)


# SAVE -------------------------------------------------------------------------

write_csv(PROD, "K:/Github/tariflohnmonitor/src/data/PROD.csv")
write_csv(VPI, "K:/Github/tariflohnmonitor/src/data/VPI.csv")
write_csv(TLI, "K:/Github/tariflohnmonitor/src/data/TLI.csv")


# TEST -------------------------------------------------------------------------
