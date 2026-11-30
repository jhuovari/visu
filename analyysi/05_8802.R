suppressMessages({library(dplyr); library(tidyr)})
d <- readRDS("tuonti_cn8_raaka.rds") |>
  transmute(cn8 = as.character(`Classification of Products CN8`),
            kk = as.Date(paste0(as.character(`Time period`), "01"), "%Y%m%d"), v = values)
options(width=200)
w <- d |> filter(grepl("^8802", cn8), !is.na(v)) |> mutate(kk=format(kk,"%Y-%m"), v=round(v/1e6,1)) |> pivot_wider(names_from=cn8, values_from=v)
print(as.data.frame(w), na.print="")
