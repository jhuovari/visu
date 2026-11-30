suppressMessages({library(dplyr)})
options(width=220)
x <- readRDS("x_jan_sep.rds"); n <- readRDS("cn8_nimet.rds") |> rename(cn8=code)
y <- x |> left_join(n, by="cn8") |>
  filter(grepl("^(8471|8473|8517|8542|8504|8502|8535|8536|8537|8544|8418|8415|8419|8414|8413|7308|9403|8507|8503|8501|8538|8532|8533|9032|8543|8708)", cn8)) |>
  filter(abs(dv) >= 15e6 | v26 >= 100e6) |> arrange(cn8) |>
  mutate(text = substr(sub("^\\(\\d+--[\\d.]*\\)\\s*","",text, perl=TRUE),1,95), across(c(v26,v25,dv), ~round(.x/1e6,1)))
print(as.data.frame(y), right=FALSE)
