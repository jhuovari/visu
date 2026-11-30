# Tuonti CN8-tasolla Uljas-tietokannasta (Tulli), kuukausittain, kaikki maat, arvo (EUR)
library(uljas); library(dplyr)
f_uusi <- "/DATABASE/01 ULKOMAANKAUPPATILASTOT/01 CN/ULJAS_CN"
f_vanha <- "/DATABASE/01 ULKOMAANKAUPPATILASTOT/01 CN/ULJAS_CN2"

hae <- function(f, kk) {
  uljas_data(
    classifiers = list(
      "Classification of Products CN8" = "=ALL",
      "Time period" = kk, Flow = "1",
      "Continents and groups" = "00", Indicators = "V1"),
    ifile = f, naming = "id", max_cells = 60000)
}
kk_vanha <- format(seq(as.Date("2023-01-01"), as.Date("2025-12-01"), "month"), "%Y%m")
kk_uusi  <- format(seq(as.Date("2026-01-01"), as.Date("2026-09-01"), "month"), "%Y%m")
paloita <- function(x, n) split(x, ceiling(seq_along(x) / n))
res <- list()
for (p in paloita(kk_vanha, 3)) { message(p[1]); res[[length(res)+1]] <- hae(f_vanha, p) }
for (p in paloita(kk_uusi, 3))  { message(p[1]); res[[length(res)+1]] <- hae(f_uusi, p) }
d <- bind_rows(lapply(res, as.data.frame))
saveRDS(d, "tuonti_cn8_raaka.rds")
str(d); print(head(d))
