suppressMessages({library(dplyr)})
options(width=230)
x <- readRDS("x_jan_sep.rds"); n <- readRDS("cn8_nimet.rds") |> rename(cn8=code)
y <- x |> left_join(n, by="cn8") |> filter(grepl("^(850213|85042|850440|8535|8537|841869|841510|841581|841582|841583|841950|8471(41|49|50|70|80|90)|847330)", cn8), v26+v25>0) |>
  arrange(cn8) |> mutate(text = substr(sub("^\\(\\d+--[\\d.]*\\)\\s*","",text, perl=TRUE),1,80), across(c(v26,v25,dv), ~round(.x/1e6,1)))
print(as.data.frame(y), right=FALSE)
Rscript <- NULL
