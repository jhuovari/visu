suppressMessages({library(dplyr); library(tidyr)})
d <- readRDS("tuonti_cn8_raaka.rds") |>
  transmute(cn8 = as.character(`Classification of Products CN8`),
            kk = as.Date(paste0(as.character(`Time period`), "01"), "%Y%m%d"), v = values) |>
  filter(cn8 != "00 - 99", !is.na(v))
a <- d |> filter(kk>="2026-01-01") |> group_by(cn8) |> summarise(v26=sum(v))
b <- d |> filter(kk>="2025-01-01", kk<="2025-09-01") |> group_by(cn8) |> summarise(v25=sum(v))
x <- full_join(a,b,by="cn8") |> mutate(across(c(v26,v25), ~replace_na(.x,0)), dv=v26-v25)
cat("Kokonaismuutos Jan-Sep (mrd):", sum(x$dv)/1e9, " taso25:", sum(x$v25)/1e9, " taso26:", sum(x$v26)/1e9, "\n")
cat("Vain 2026 -koodit:", sum(x$v25==0 & x$v26>0), " arvo mrd:", sum(x$v26[x$v25==0])/1e9, "\n")
cat("Vain 2025 -koodit:", sum(x$v26==0 & x$v25>0), " arvo mrd:", sum(x$v25[x$v26==0])/1e9, "\n")
options(width=200)
print(as.data.frame(x |> arrange(desc(dv)) |> head(40) |> mutate(across(c(v26,v25,dv), ~round(.x/1e6,1)))))
cat("\nPienimmät (suurimmat laskut)\n")
print(as.data.frame(x |> arrange(dv) |> head(15) |> mutate(across(c(v26,v25,dv), ~round(.x/1e6,1)))))
saveRDS(x, "x_jan_sep.rds")
