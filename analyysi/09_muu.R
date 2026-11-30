suppressMessages({library(dplyr)}); options(width=200)
x <- readRDS("x_jan_sep.rds"); n <- readRDS("cn8_nimet.rds") |> rename(cn8=code)
r <- x |> filter(!grepl("^(88023000|847141|847149|847150|847170|847180|847190|847330|850213|85042[123]|8535|85371|85372|8415[1-8]|841869|841950|85423|27|26|72|74|75|76|78|79|80|81|8703|99999999)", cn8)) |>
  mutate(ch = substr(cn8,1,2)) |> group_by(ch) |> summarise(dv=sum(dv)/1e9, v25=sum(v25)/1e9) |> arrange(desc(dv))
print(as.data.frame(head(r,8)))
print(as.data.frame(x |> filter(grepl("^(27|26|74|72)", cn8)) |> arrange(desc(dv)) |> head(8) |> left_join(n,by="cn8") |> mutate(text=substr(text,1,70), dv=round(dv/1e6), v25=round(v25/1e6),v26=round(v26/1e6))))
