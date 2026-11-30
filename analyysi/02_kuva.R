library(dplyr); library(tidyr)
d <- readRDS("tuonti_cn8_raaka.rds") |>
  transmute(cn8 = as.character(`Classification of Products CN8`),
            kk = as.Date(paste0(as.character(`Time period`), "01"), "%Y%m%d"), v = values)
tot <- d |> filter(cn8 == "00 - 99") |> arrange(kk)
d8 <- d |> filter(cn8 != "00 - 99", !is.na(v))
cat("Summa CN8 vs kokonaisrivi (max suht. ero):\n")
chk <- d8 |> group_by(kk) |> summarise(s = sum(v)) |> left_join(tot, by="kk") |> mutate(ero = s/v-1)
print(summary(chk$ero))
# 12 kk liukuva summa ja vuosikasvu
tot <- tot |> mutate(ls12 = as.numeric(stats::filter(v, rep(1,12), sides=1)),
                     yoy = v/lag(v,12)-1, yoy12 = ls12/lag(ls12,12)-1)
print(as.data.frame(tot |> filter(kk >= "2025-01-01") |> mutate(v=round(v/1e6), ls12=round(ls12/1e6), yoy=round(100*yoy,1), yoy12=round(100*yoy12,1)) |> select(kk,v,yoy,ls12,yoy12)))
# kuukausien lkm / koodien lkm vuosittain
print(d8 |> mutate(y=format(kk,"%Y")) |> group_by(y) |> summarise(koodeja=n_distinct(cn8), summa_mrd=sum(v)/1e9))
