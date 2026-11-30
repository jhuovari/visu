# Suomen tuonnin kasvun erittely CN8-koodeittain: hävittäjät ja datakeskusrakentaminen
suppressMessages({library(dplyr); library(tidyr); library(ggplot2); library(ggcustom)})
options(width = 200)

nimet <- readRDS("cn8_nimet.rds") |> rename(cn8 = code)
d <- readRDS("tuonti_cn8_raaka.rds") |>
  transmute(cn8 = as.character(`Classification of Products CN8`),
            kk = as.Date(paste0(as.character(`Time period`), "01"), "%Y%m%d"), v = values) |>
  filter(cn8 != "00 - 99", !is.na(v))

# --- Ryhmittely CN8-koodien etuliitteillä (määritelty etukäteen koko nimikeryhmistä) ----
ryhma <- function(cn8) {
  case_when(
    grepl("^88023000", cn8) ~ "Hävittäjät (CN 8802 30)",
    grepl("^(847141|847149|847150|847170|847180|847190|847330)", cn8) ~ "Datakeskus: IT-laitteet",
    grepl("^(850213|85042[123]|8535|85371|85372|8415[1-8]|841869|841950)", cn8) ~ "Datakeskus: sähkö- ja jäähdytysinfra",
    grepl("^85423", cn8) ~ "Integroidut piirit (ei datakeskusrajauksessa)",
    grepl("^27", cn8) ~ "Energia (luku 27)",
    grepl("^(26|72|74|75|76|78|79|80|81)", cn8) ~ "Malmit ja metallit",
    grepl("^8703", cn8) ~ "Henkilöautot",
    cn8 == "99999999" ~ "Luottamukselliset (99999999)",
    TRUE ~ "Muu tuonti")
}
d <- d |> mutate(ryhma = ryhma(cn8))
jarj <- c("Hävittäjät (CN 8802 30)", "Datakeskus: IT-laitteet", "Datakeskus: sähkö- ja jäähdytysinfra",
          "Integroidut piirit (ei datakeskusrajauksessa)", "Energia (luku 27)", "Malmit ja metallit",
          "Henkilöautot", "Luottamukselliset (99999999)", "Muu tuonti")

# --- Tammi–syyskuu 2026 vs 2025 ---------------------------------------------------------
vertailu <- d |>
  filter(format(kk, "%m") <= "09", kk >= "2025-01-01") |>
  mutate(v_ = ifelse(kk >= "2026-01-01", "v26", "v25")) |>
  group_by(ryhma, v_) |> summarise(v = sum(v) / 1e9, .groups = "drop") |>
  pivot_wider(names_from = v_, values_from = v) |>
  mutate(muutos = v26 - v25, kasvu_pros = 100 * (v26 / v25 - 1)) |>
  mutate(ryhma = factor(ryhma, jarj)) |> arrange(ryhma)
kok <- sum(vertailu$v25); kok26 <- sum(vertailu$v26)
vertailu <- vertailu |> mutate(osuus_kasvusta_pp = 100 * muutos / kok)
cat("\nTammi–syyskuu: tuonti", round(kok, 1), "->", round(kok26, 1), "mrd €, kasvu",
    round(100 * (kok26 / kok - 1), 1), "%\n")
print(as.data.frame(vertailu |> mutate(across(where(is.numeric), ~round(.x, 2)))))

# Ilman hävittäjiä ja datakeskuskoreja
dc <- c("Datakeskus: IT-laitteet", "Datakeskus: sähkö- ja jäähdytysinfra")
v26 <- vertailu$v26; v25 <- vertailu$v25; r <- as.character(vertailu$ryhma)
laske <- function(pois) { i <- !(r %in% pois); 100 * (sum(v26[i]) / sum(v25[i]) - 1) }
cat("\nKasvu ilman hävittäjiä:", round(laske(jarj[1]), 1), "%\n",
    "Kasvu ilman hävittäjiä ja datakeskuksia (IT + infra):", round(laske(c(jarj[1], dc)), 1), "%\n",
    "Kasvu ilman hävittäjiä, datakeskuksia ja IC-piirejä:", round(laske(c(jarj[1], dc, jarj[4])), 1), "%\n")
cat("Hävittäjät+datakeskus (IT+infra) osuus kasvusta:",
    round(100 * sum(vertailu$muutos[r %in% c(jarj[1], dc)]) / sum(vertailu$muutos), 1), "%\n")
cat("Samoin IT-ydin pelkästään:", round(100 * vertailu$muutos[r == dc[1]] / sum(vertailu$muutos), 1), "%\n")

# --- Kuukausisarjat: 12 kk liukuva summa ja vuosikasvun kontribuutiot -----------------------
kk <- d |> group_by(kk, ryhma) |> summarise(v = sum(v) / 1e9, .groups = "drop") |>
  complete(kk, ryhma, fill = list(v = 0)) |> arrange(ryhma, kk) |>
  group_by(ryhma) |> mutate(yoy_muutos = v - lag(v, 12)) |> ungroup()
tot <- kk |> group_by(kk) |> summarise(v = sum(v), .groups = "drop") |> arrange(kk) |>
  mutate(yoy = 100 * (v / lag(v, 12) - 1))
kontr <- kk |> filter(kk >= "2025-01-01") |>
  left_join(tot |> transmute(kk, v_tot_ed = lag(v, 12)), by = "kk") |>
  mutate(kontr_pp = 100 * yoy_muutos / v_tot_ed, ryhma = factor(ryhma, jarj))
write.csv(kontr |> select(kk, ryhma, v_mrd = v, yoy_muutos_mrd = yoy_muutos, kontribuutio_pp = kontr_pp),
          "kontribuutiot_kuukausi.csv", row.names = FALSE)

# Kuukausitaulukko
cat("\nVuosikasvu ja kontribuutiot kuukausittain (pp):\n")
print(as.data.frame(kontr |> filter(kk >= "2026-01-01") |>
  select(kk, ryhma, kontr_pp) |> mutate(kontr_pp = round(kontr_pp, 1)) |>
  pivot_wider(names_from = ryhma, values_from = kontr_pp) |>
  left_join(tot |> transmute(kk, yoy = round(yoy, 1)), by = "kk")))

# --- Koodikohtainen erittely ---------------------------------------------------------------
koodit <- d |> filter(ryhma %in% jarj[1:4]) |>
  mutate(per = ifelse(kk >= "2026-01-01", "v26", ifelse(kk >= "2025-01-01" & kk <= "2025-09-01", "v25", NA))) |>
  filter(!is.na(per)) |> group_by(ryhma, cn8, per) |> summarise(v = sum(v) / 1e6, .groups = "drop") |>
  pivot_wider(names_from = per, values_from = v, values_fill = 0) |> mutate(muutos = v26 - v25) |>
  left_join(nimet, by = "cn8") |>
  mutate(text = substr(sub("^\\(\\d+--[\\d.]*\\)\\s*", "", text, perl = TRUE), 1, 90)) |>
  arrange(ryhma, desc(muutos))
write.csv(koodit, "koodit_ryhmittain.csv", row.names = FALSE)
cat("\nSuurimmat koodit ryhmittäin (milj. €):\n")
print(as.data.frame(koodit |> group_by(ryhma) |> slice_head(n = 6) |>
  mutate(across(c(v25, v26, muutos), ~round(.x, 1)))), right = FALSE)
write.csv(vertailu, "ryhmat_jan_sep.csv", row.names = FALSE)

# --- Kuviot ------------------------------------------------------------------------------
set_vm()
vari <- setNames(c("#1b4f9c", "#e8743b", "#7fb069", "#b9a44c", "#8c8c8c", "#5aa9c9", "#b87fbd", "#cfcfcf", "#e0e0e0"), jarj)
p1 <- ggplot(kontr |> filter(kk >= "2025-07-01"), aes(kk, kontr_pp, fill = ryhma)) +
  geom_col(width = 25, colour = NA) +
  geom_line(data = tot |> filter(kk >= "2025-07-01"), aes(kk, yoy), inherit.aes = FALSE, linewidth = 0.8) +
  scale_fill_manual(values = vari, name = NULL) +
  labs(title = "Tuonnin vuosikasvu ja ryhmien kontribuutiot",
       subtitle = "Arvon vuosimuutos, %; palkit = kontribuutio, %-yks.; viiva = kokonaiskasvu",
       x = NULL, y = NULL, caption = "Lähde: Tulli (Uljas, CN8), VM:n laskelmat.") +
  scale_x_date(date_breaks = "2 months", date_labels = "%m/%y") +
  guides(fill = guide_legend(ncol = 3)) + theme(legend.position = "bottom")
ggsave("kuvio_kontribuutiot.png", p1, width = 9, height = 6.5, dpi = 200)

p2 <- ggplot(vertailu |> filter(ryhma != "Muu tuonti"), aes(muutos, reorder(ryhma, muutos), fill = ryhma)) +
  geom_col(show.legend = FALSE, colour = NA) + scale_fill_manual(values = vari) +
  labs(title = "Tuonnin muutos tammi–syyskuu 2026 vs 2025", subtitle = "Mrd. euroa",
       x = NULL, y = NULL, caption = "Lähde: Tulli (Uljas, CN8), VM:n laskelmat.")
ggsave("kuvio_muutos_ryhmittain.png", p2, width = 9, height = 4.5, dpi = 200)

# Hävittäjät ja datakeskus kuukausittain
p3 <- kk |> filter(ryhma %in% jarj[1:3], kk >= "2025-01-01") |>
  ggplot(aes(kk, v * 1000, fill = factor(ryhma, jarj))) + geom_col(width = 25, colour = NA) +
  facet_wrap(~factor(ryhma, jarj), ncol = 1, scales = "free_y") + scale_fill_manual(values = vari) +
  labs(title = "Hävittäjien ja datakeskusten tuonti kuukausittain", subtitle = "Milj. euroa", x = NULL, y = NULL,
       caption = "Lähde: Tulli (Uljas, CN8).") + theme(legend.position = "none")
ggsave("kuvio_kuukausittain.png", p3, width = 9, height = 7, dpi = 200)
