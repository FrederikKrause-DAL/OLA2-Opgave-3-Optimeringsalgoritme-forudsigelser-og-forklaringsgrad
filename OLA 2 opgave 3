# =============================================================================
# OLA 2 – OPGAVE 3 MED DE NYESTE DATA FRA DANMARKS STATISTIK
# Hele koden i én fil: henter data, laver opgave 2-modellerne og hele opgave 3.
# Kør hele filen fra toppen: Cmd + A og derefter Cmd + Enter.
#
# Første gang (fjern # og kør linjerne én gang):
# install.packages(c("remotes", "tidyr", "ggrepel"))
# remotes::install_github("rOpenGov/dkstat")
# =============================================================================

library(dkstat)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggrepel)


# DEL 1: Hent de nyeste data fra Danmarks Statistik ---------------------------
# Samme metode som i vores OLA 3: pakken dkstat henter direkte fra DST's API.

# Forbrugertillid (FORV1): alle spørgsmål, alle måneder
forv1_meta <- dst_meta("FORV1", lang = "da")
forv1 <- dst_get_data(table = "FORV1",
                      query = list(INDIKATOR = "*", Tid = "*"),
                      meta_data = forv1_meta, lang = "da",
                      parse_dst_tid = FALSE)

# Husholdningernes forbrugsudgift (NKN1), 2020-priser, kædede værdier
nkn1_meta <- dst_meta("NKN1", lang = "da")
tekst_fra_id <- function(meta, variabel, id) {
  v <- meta$values[[variabel]]
  v$text[match(id, v$id)]
}
saeson_tekster <- nkn1_meta$values[["SÆSON"]]$text
saeson <- saeson_tekster[!grepl("ikke", saeson_tekster, ignore.case = TRUE)][1]   # RETTET: sæsonkorrigeret

nkn1 <- dst_get_data(table = "NKN1",
                     query = list(
                       TRANSAKT  = tekst_fra_id(nkn1_meta, "TRANSAKT", "P31S14D"),
                       PRISENHED = tekst_fra_id(nkn1_meta, "PRISENHED", "LKV_M"),
                       "SÆSON"   = saeson,
                       Tid = "*"),
                     meta_data = nkn1_meta, lang = "da",
                     parse_dst_tid = FALSE)

cat("Nyeste måned for forbrugertillid:", max(forv1$TID), "\n")
cat("Nyeste kvartal for forbrug:", max(nkn1$TID), "\n")


# DEL 2: Byg data som i opgave 2 -----------------------------------------------

# DST's indikator og DI's fire spørgsmål (DI = gennemsnittet af de fire)
dst_tekst <- "Forbrugertillidsindikatoren"
di_tekster <- c(
  "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
  "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
  "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
  "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
)
find_spg <- function(tekst) grepl(tekst, forv1$INDIKATOR, fixed = TRUE)

di_maaned <- forv1[Reduce(`|`, lapply(di_tekster, find_spg)), ] %>%
  group_by(maaned = TID) %>%
  summarise(DI_FTI = mean(value), antal = n(), .groups = "drop") %>%
  filter(antal == 4)                       # kun måneder med alle fire spørgsmål

dst_maaned <- forv1[find_spg(dst_tekst), ] %>%
  transmute(maaned = TID, DST_FTI = value)

# Fra måneder til kvartaler (gennemsnit af månederne i kvartalet)
ftillid_kvartal <- di_maaned %>%
  inner_join(dst_maaned, by = "maaned") %>%
  mutate(kvartal = paste0(substr(maaned, 1, 4), "K",
                          ceiling(as.numeric(substr(maaned, 6, 7)) / 3))) %>%
  group_by(kvartal) %>%
  summarise(DI_FTI = mean(DI_FTI), DST_FTI = mean(DST_FTI), .groups = "drop")

# Forbrug: årlig realvækst = vækst i forhold til samme kvartal året før
forbrug_kvartal <- nkn1 %>%
  transmute(kvartal = TID, forbrug = value) %>%
  filter(kvartal >= "1999K1") %>%
  arrange(kvartal) %>%
  mutate(realvaekst = (forbrug / lag(forbrug, 4) - 1) * 100)

# Saml data og afrund som i opgave 2
analyse_2 <- forbrug_kvartal %>%
  select(kvartal, realvaekst) %>%
  left_join(ftillid_kvartal, by = "kvartal") %>%
  filter(!is.na(realvaekst)) %>%
  mutate(realvaekst = round(realvaekst, 1),
         DI_FTI     = round(DI_FTI, 1),
         DST_FTI    = round(DST_FTI, 1))

# Opgave 2-modellerne på alle kvartaler med data (nu til og med det nyeste)
analyse_22_train <- analyse_2 %>%
  filter(!is.na(realvaekst), !is.na(DI_FTI), !is.na(DST_FTI))

cat("Periode:", min(analyse_22_train$kvartal), "til", max(analyse_22_train$kvartal),
    "-", nrow(analyse_22_train), "kvartaler\n")

model_DI_22  <- lm(realvaekst ~ DI_FTI,  data = analyse_22_train)
model_DST_22 <- lm(realvaekst ~ DST_FTI, data = analyse_22_train)

summary(model_DI_22)
summary(model_DST_22)


# DEL 3: OPGAVE 3 ---------------------------------------------------------------

#Opgave 3 – Optimeringsalgoritme, forudsigelser og forklaringsgrad


#Opgave 3.1 – Modellens forudsigelser-----------
#Med udgangspunkt i jeres besvarelse i opgave 2, bedes I beregne jeres estimerede værdier for den
#kvartalsvise årlige vækstrate i husholdningernes forbrug. (hint: I skal gange jeres estimerede koefficienter med x-variablene fra den estimerede model).

# Estimeret vækst = konstantled + hældning * FTI
# Vi henter koefficienterne med coef() i stedet for at skrive tallene ind i hånden.
# Så bruger vi R's fulde præcision, og koden passer stadig, hvis data ændres.
analyse_3 <- analyse_22_train %>%
  mutate(
    estimeret_DI =
      coef(model_DI_22)[1] +
      coef(model_DI_22)[2] * DI_FTI,
    
    estimeret_DST =
      coef(model_DST_22)[1] +
      coef(model_DST_22)[2] * DST_FTI
  )
analyse_3

# Eksempel: se første række af analyse_3 (2000K1). estimeret_DI = konstantled + hældning * DI_FTI.
# Forskellen mellem den faktiske og den estimerede vækst er en residual, som vi ser på i 3.2.

# Hældningen viser en SAMMENHÆNG, ikke en årsag eller en sikker forudsigelse
# coef() henter modellens koefficienter: [1] = konstantled, [2] = hældning
coef(model_DI_22)[2]    # hældning i DI-modellen
coef(model_DST_22)[2]   # hældning i DST-modellen
# Når DI-FTI er 1 nettotal højere, stiger den estimerede årlige realvækst med hældningen (i procentpoint).

# Kontrol: giver vores egen udregning det samme som R's fitted() for ALLE kvartaler? (TRUE = ja)
all.equal(as.numeric(analyse_3$estimeret_DI),  as.numeric(fitted(model_DI_22)))
all.equal(as.numeric(analyse_3$estimeret_DST), as.numeric(fitted(model_DST_22)))

# Evaluering: faktisk og estimeret vækst over tid
# Tidsvariabel til x-aksen: fx "2020K2" bliver til 2020,25
analyse_3 <- analyse_3 %>%
  mutate(
    aar = as.numeric(substr(kvartal, 1, 4)),
    k   = as.numeric(substr(kvartal, 6, 6)),
    tid = aar + (k - 1) / 4
  )

ggplot(analyse_3, aes(x = tid)) +
  geom_line(aes(y = realvaekst,
                colour = "Faktisk")) +
  geom_line(aes(y = estimeret_DI,
                colour = "Estimeret (DI)")) +
  geom_line(aes(y = estimeret_DST,
                colour = "Estimeret (DST)")) +
  labs(
    title = "Faktisk og estimeret realvækst",
    x = "År", y = "Årlig realvækst (%)",
    colour = "") +
  scale_colour_manual(values = c("Faktisk" = "black",            # RETTET: faste farver
                                 "Estimeret (DI)" = "#1F5FA8",   # DI blå
                                 "Estimeret (DST)" = "#C62828")) + # DST rød
  theme_minimal(base_size = 13)




#Opgave 3.2 – Residualer------------
#Med udgangspunkt i jeres besvarelse i opgave 3.1, bedes I beregne residualer for henholdsvis DI's
#og DST's forbrugertillidsindikator og plot disse i forhold til jeres forudsagte resultater fra opgave
#3.1 for de to modeller

# Residual = faktisk værdi - estimeret værdi
analyse_3 <- analyse_3 %>%
  mutate(
    residual_DI  = realvaekst - estimeret_DI,
    residual_DST = realvaekst - estimeret_DST
  )

analyse_3$residual_DI[1]
# Første række = 2000K1

# Kontrol: giver vores residualer det samme som R's residuals() for ALLE kvartaler? (TRUE = ja)
all.equal(as.numeric(analyse_3$residual_DI),  as.numeric(residuals(model_DI_22)))
all.equal(as.numeric(analyse_3$residual_DST), as.numeric(residuals(model_DST_22)))

# Figur 8: residualplot for DI-modellen (samme stil som i rapporten)
ggplot(analyse_3, aes(x = estimeret_DI, y = residual_DI)) +
  geom_point(size = 1.5, colour = "#1F5FA8") +   # RETTET: DI blå
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_continuous(breaks = seq(-6, 6, 1)) +
  scale_y_continuous(breaks = seq(-8, 10, 2)) +
  labs(x = "Estimeret år-til-år-vækst (%)",
       y = "Residual (procentpoint)") +
  theme_classic(base_size = 13)

# Figur 9: residualplot for DST-modellen (samme stil som i rapporten)
ggplot(analyse_3, aes(x = estimeret_DST, y = residual_DST)) +
  geom_point(size = 1.5, colour = "#C62828") +   # RETTET: DST rød
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_continuous(breaks = seq(-6, 6, 1)) +
  scale_y_continuous(breaks = seq(-8, 10, 2)) +
  labs(x = "Estimeret år-til-år-vækst (%)",
       y = "Residual (procentpoint)") +
  theme_classic(base_size = 13)

# Fejlen omkring sit eget gennemsnit
mean(analyse_3$residual_DI)    # ca. 0 (fx 1e-16 = 0)
mean(analyse_3$residual_DST)   # ca. 0
sigma(model_DI_22)             # residual standard error (procentpoint)
sigma(model_DST_22)            # residual standard error (procentpoint)

# Fordelingen af fejlene: begge modeller i samme figur
residual_lang <- analyse_3 %>%
  select(kvartal, tid, residual_DI, residual_DST) %>%
  pivot_longer(
    cols = c(residual_DI, residual_DST),
    names_to = "model",
    values_to = "residual"
  ) %>%
  mutate(model = ifelse(model == "residual_DI", "DI-modellen", "DST-modellen"))

ggplot(residual_lang, aes(x = residual, fill = model)) +
  geom_histogram(binwidth = 1) +
  scale_fill_manual(values = c("DI-modellen" = "#1F5FA8", "DST-modellen" = "#C62828"),
                    guide = "none") +   # RETTET: DI blå, DST rød
  geom_vline(xintercept = 0,
             linetype = "dashed") +
  facet_wrap(~ model) +
  labs(
    title = "Fordelingen af residualerne",
    x = "Residual (procentpoint)",
    y = "Antal kvartaler") +
  theme_minimal(base_size = 13)


# Fejlene over tid – de 5 største fejl (målt i absolut værdi) for hver model
top5 <- residual_lang %>%
  group_by(model) %>%
  slice_max(abs(residual), n = 5) %>%
  ungroup()
top5

# Simpel version (den der står i rapporten)
ggplot(residual_lang, aes(x = tid, y = residual, fill = residual > 0)) +
  geom_col() +
  geom_hline(yintercept = 0) +
  geom_text_repel(data = top5, aes(label = kvartal)) +
  facet_wrap(~ model, ncol = 1) +
  labs(title = "Residualer over tid",
       x = "År", y = "Residual (procentpoint)")


# ---------------------------------------------------------------------------
# KOMPLEKS KODE FOR AT GØRE MODELLEN FLOTTERE
# Samme figur som ovenfor, men med farver (DI blå, DST rød), grå felter for kriserne
# og labels, der ikke overlapper. Det er denne version, der er brugt som figur 11 i rapporten.
# ---------------------------------------------------------------------------
# Figur 11: farver efter model (DI blå, DST rød) – den version, der er brugt i rapporten   # RETTET
residual_lang <- residual_lang %>%
  mutate(farve = paste(model, ifelse(residual > 0, "over", "under")))

ggplot(residual_lang, aes(x = tid, y = residual)) +
  # Grå felter: finanskrise og corona
  annotate("rect", xmin = 2008.75, xmax = 2010, ymin = -Inf, ymax = Inf,
           fill = "grey90") +
  annotate("rect", xmin = 2020, xmax = 2022, ymin = -Inf, ymax = Inf,
           fill = "grey90") +
  geom_col(aes(fill = farve)) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  # Labels over de positive fejl
  geom_text_repel(data = filter(top5, residual > 0),
                  aes(label = kvartal),
                  nudge_y = 3, direction = "x", size = 3.2,
                  segment.color = "grey50", min.segment.length = 0,
                  box.padding = 0.5, seed = 1) +
  # Labels under de negative fejl
  geom_text_repel(data = filter(top5, residual < 0),
                  aes(label = kvartal),
                  nudge_y = -3, direction = "x", size = 3.2,
                  segment.color = "grey50", min.segment.length = 0,
                  box.padding = 0.5, seed = 1) +
  scale_fill_manual(values = c("DI-modellen over"   = "#1F5FA8",    # RETTET: DI blå
                               "DI-modellen under"  = "#9DBBE0",
                               "DST-modellen over"  = "#C62828",    # RETTET: DST rød
                               "DST-modellen under" = "#EFA3A3"),
                    guide = "none") +
  scale_x_continuous(breaks = seq(2000, 2030, 2)) +
  scale_y_continuous(expand = expansion(mult = 0.3)) +
  facet_wrap(~ model, ncol = 1) +
  labs(title = "Residualer over tid",
       subtitle = paste0("Mørk søjle: faktisk vækst højere end estimeret · ",
                         "Lys søjle: lavere end estimeret\n",
                         "Grå felter: finanskrisen (2008K4–2009K4) og corona (2020–2021)"),
       x = NULL, y = "Residual (procentpoint)") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0),
        plot.title = element_text(face = "bold"))

# Hvor stor en del af DI-modellens samlede kvadrerede fejl kommer fra coronaårene 2020-2021?
aar <- substr(analyse_3$kvartal, 1, 4)
corona <- aar %in% c("2020", "2021")
with(analyse_3,
     sum(residual_DI[corona]^2) / sum(residual_DI^2) * 100)




#Opgave 3.3 – RSS og TSS -----------
# Bemærk: Opgaveteksten til 3.3 er ved en fejl en kopi af 3.2.
# Vi går ud fra overskriften og beregner RSS og TSS på de samme kvartaler som i 3.1.

# RSS: summen af de kvadrerede residualer (den uforklarede variation)
RSS_DI  <- sum(analyse_3$residual_DI^2)
RSS_DST <- sum(analyse_3$residual_DST^2)
RSS_DI
RSS_DST

# TSS: den samlede kvadrerede variation i realvæksten omkring gennemsnittet
# with() betyder, at R finder kolonnerne i analyse_3
TSS <- with(analyse_3,
            sum((realvaekst - mean(realvaekst))^2))
TSS
# TSS er ens for begge modeller, fordi de har samme y-værdier og samme kvartaler

# Uforklaret andel i procent
# Tabel 6 i rapporten (to decimaler med komma)
tabel_6 <- data.frame(
  Maal = c("RSS", "TSS"),
  DI   = format(round(c(RSS_DI,  TSS), 2), decimal.mark = ","),
  DST  = format(round(c(RSS_DST, TSS), 2), decimal.mark = ",")
)
tabel_6

RSS_DI  / TSS * 100   # uforklaret andel i procent
RSS_DST / TSS * 100




#Opgave 3.4 – Forklaringsgraden -----------
#Opstil ligningen for forklaringsgraden og brug denne til at beregne forklaringsgraden for jeres
#model i opgave 2.

# R² = 1 - RSS / TSS  (den forklarede andel af variationen)
R2_DI  <- 1 - RSS_DI / TSS
R2_DST <- 1 - RSS_DST / TSS
R2_DI
R2_DST
# Samme som summary()$r.squared i opgave 2

# Figur 12: forklaret og uforklaret variation – den version, der er brugt i rapporten   # RETTET
r2_tabel <- data.frame(
  model = rep(c("DI-modellen", "DST-modellen"), each = 2),
  del   = rep(c("Forklaret", "Ikke forklaret"), times = 2),
  pct   = c(R2_DI, 1 - R2_DI, R2_DST, 1 - R2_DST) * 100
) %>%
  mutate(farve = paste(model, del),
         del = factor(del, levels = c("Ikke forklaret", "Forklaret")))

ggplot(r2_tabel, aes(x = model, y = pct, fill = farve, group = del)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(format(round(pct, 1), decimal.mark = ","), " %")),
            position = position_stack(vjust = 0.5),
            colour = "white", size = 4.5, fontface = "bold") +
  scale_fill_manual(values = c("DI-modellen Forklaret"       = "#1F5FA8",   # RETTET: DI blå
                               "DI-modellen Ikke forklaret"  = "#9DBBE0",
                               "DST-modellen Forklaret"      = "#C62828",   # RETTET: DST rød
                               "DST-modellen Ikke forklaret" = "#EFA3A3"),
                    guide = "none") +
  labs(title = "Forklaret og uforklaret variation",
       subtitle = "Mørk del: forklaret (R²) · Lys del: ikke forklaret",
       x = "", y = "Procent af den samlede variation") +
  theme_minimal(base_size = 13)

# Er sammenhængen stabil over tid? Samme DI-model på to halvdele af perioden
tidlig      <- analyse_3 %>% filter(kvartal <= "2012K4")
sen         <- analyse_3 %>% filter(kvartal >= "2013K1")
uden_corona <- analyse_3 %>%
  filter(!aar %in% c(2020, 2021))

summary(lm(realvaekst ~ DI_FTI, data = tidlig))$r.squared        # 2000K1-2012K4
summary(lm(realvaekst ~ DI_FTI, data = sen))$r.squared           # 2013K1 til nyeste kvartal
summary(lm(realvaekst ~ DI_FTI, data = uden_corona))$r.squared   # uden 2020-2021


# =============================================================================
# TAL TIL RAPPORTEN – samler de vigtigste tal fra opgave 3
# =============================================================================
cat("\n===== TAL TIL OPGAVE 3 =====\n")
cat("Periode:", min(analyse_3$kvartal), "-", max(analyse_3$kvartal), "|", nrow(analyse_3), "kvartaler\n")
cat("Koefficienter DI:", round(coef(model_DI_22), 5), "| DST:", round(coef(model_DST_22), 5), "\n")
cat("2000K1: faktisk", analyse_3$realvaekst[1], "| estimeret DI", round(analyse_3$estimeret_DI[1], 4),
    "| residual DI", round(analyse_3$residual_DI[1], 4), "\n")
cat("Residual standard error: DI", round(sigma(model_DI_22), 2), "| DST", round(sigma(model_DST_22), 2), "\n")
cat("Største residual DI:", round(max(analyse_3$residual_DI), 2), "| mindste:", round(min(analyse_3$residual_DI), 2), "\n")
cat("Største residual DST:", round(max(analyse_3$residual_DST), 2), "| mindste:", round(min(analyse_3$residual_DST), 2), "\n")
cat("Antal kvartaler med fejl mellem -4 og 4: DI", sum(abs(analyse_3$residual_DI) <= 4),
    "| DST", sum(abs(analyse_3$residual_DST) <= 4), "\n")
cat("Top 5 største fejl:\n"); print(as.data.frame(top5 %>% mutate(residual = round(residual, 2)) %>% select(model, kvartal, residual)))
cat("Positive residualer i alle kvartaler siden 2024K2? DI:",
    all(analyse_3$residual_DI[analyse_3$kvartal >= "2024K2"] > 0), "| DST:",
    all(analyse_3$residual_DST[analyse_3$kvartal >= "2024K2"] > 0), "\n")
cat("Residualer 2023K1 og frem:\n")
print(as.data.frame(analyse_3 %>% filter(kvartal >= "2023K1") %>%
  transmute(kvartal, DI = round(residual_DI, 2), DST = round(residual_DST, 2))))
cat("Coronaårenes andel af RSS: DI", round(sum(analyse_3$residual_DI[corona]^2) / RSS_DI * 100, 1),
    "% | DST", round(sum(analyse_3$residual_DST[corona]^2) / RSS_DST * 100, 1), "%\n")
cat("RSS DI:", round(RSS_DI, 2), "| RSS DST:", round(RSS_DST, 2), "| TSS:", round(TSS, 2), "\n")
cat("R2 DI:", round(R2_DI, 5), "| R2 DST:", round(R2_DST, 5), "\n")
cat("Stabilitet R2 DI: 2000-2012", round(100 * summary(lm(realvaekst ~ DI_FTI, data = tidlig))$r.squared),
    "% | 2013-2026", round(100 * summary(lm(realvaekst ~ DI_FTI, data = sen))$r.squared),
    "% | uden corona", round(100 * summary(lm(realvaekst ~ DI_FTI, data = uden_corona))$r.squared), "%\n")
