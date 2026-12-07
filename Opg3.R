# ==============================================================================.
# Spørgeskema og Cumulative Link Models ========================================
# ==============================================================================. 

# Pakker
library(ggplot2)
library(dplyr)
library(ordinal)
library(tidyr)

# Undersøg datasæt--------------------------------------------------------------.

regnskaber_raw <- read.csv2(file.choose(), fileEncoding = "Windows-1252")
View(regnskaber_raw)
dim(regnskaber_raw) 
names(regnskaber_raw)[1:228]
str(regnskaber_raw)
table(regnskaber_raw[[1]])

# Hvilket år vil vi bruge til analysen?-----------------------------------------.
kolonner_2021 <- c("Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.", "Antal.ansatte.Cvr.nr.", "Afkastningsgrad.2021....","Soliditetsgrad.2021....", "Balance.2021..1.000.kr.", "Likviditetsgrad.2021....")
sum(complete.cases(regnskaber_raw[kolonner_2021])) # 499

kolonner_2020 <- c("Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.", "Antal.ansatte.Cvr.nr.", "Afkastningsgrad.2020....","Soliditetsgrad.2020....", "Balance.2020..1.000.kr.", "Likviditetsgrad.2020....")
sum(complete.cases(regnskaber_raw[kolonner_2020])) #4474 -> bedre analyse med flere besvareler

# samler dårlige og dårlig svar
regnskaber_raw[[1]][regnskaber_raw[[1]] == "Dårlig"] <- "Dårlige"
table(regnskaber_raw[[1]]) 

# Beskrivende statistik, første gennemgang af data =============================.

Modeldata_2020 <- na.omit(data.frame(
  Laanesvar = regnskaber_raw$Hvordan.ser.du.mulighederne.for.at.låne.penge.til.din.virksomhed...fiktivt.spørgsmål.,
  Antal_ansatte = regnskaber_raw$Antal.ansatte.Cvr.nr.,
  Afkastningsgrad = regnskaber_raw$Afkastningsgrad.2020....,
  Balance = regnskaber_raw$Balance.2020..1.000.kr.,
  Likviditetsgrad = regnskaber_raw$Likviditetsgrad.2020....,
  Soliditetsgrad = regnskaber_raw$Soliditetsgrad.2020....
))

View(Modeldata_2020)

Modeldata_2020 <- droplevels(
  subset(Modeldata_2020, Laanesvar != "Ved ikke")
)

summary(Modeldata_2020[c(
  "Antal_ansatte",
  "Afkastningsgrad",
  "Likviditetsgrad",
  "Soliditetsgrad",
  "Balance"
)])

# Issues: Balance og Antal ansatte. Her kan vi bruge log()
# Undersøg hvad der sker med max. på likviditetsgraden?

# likviditetstjek --------------------------------------------------------------

boxplot(
  Modeldata_2020$Likviditetsgrad,
  horizontal = TRUE,
  log = "x",
  main = "Outliers i likviditetsgraden",
  xlab = "Likviditetsgrad (%) · logaritmisk akse",
  col = "#246A73"
)


outliers <- boxplot.stats(Modeldata_2020$Likviditetsgrad)$out
raekker <- which(Modeldata_2020$Likviditetsgrad %in% outliers)
data.frame(raekke = raekker, likviditetsgrad = Modeldata_2020$Likviditetsgrad[raekker])

regnskaber_raw[1:25, c("Kortfristet.gæld.2020..1.000.kr.", "Balance.2020..1.000.kr.")]
# Der ser umiddelbart ikke ud til at være en sammenhæng mellem størrelse og kortfristet gæld
# vi undersøger nærmere

likviditetstjek <- data.frame(
  Balance = regnskaber_raw$Balance.2020..1.000.kr.,
  Kortfristet_gaeld = regnskaber_raw$Kortfristet.gæld.2020..1.000.kr.,
  Omsaetningsaktiver = regnskaber_raw$Omsætningsaktiver.2020..1.000.kr.,
  Likviditetsgrad = regnskaber_raw$Likviditetsgrad.2020....
)
head(likviditetstjek[order(likviditetstjek$Kortfristet_gaeld), ], 10)

# Der er virksomheder der uafhængigt af størresle, har en meget lav gæld vs omsætningsaktvier.
# Det er reelt og vil vil ikke fjerne dem fra undersøgelsen derfor også log() på den

# plot variable ----------------------------------------------------------------

svarraekkefoelge <- c(
  "Meget dårlige", "Dårlige", "Neutrale",
  "Gode", "Meget gode")

Modeldata_2020$Laanesvar <- factor(
  Modeldata_2020$Laanesvar,
  levels = svarraekkefoelge)

plotdata <- pivot_longer(
  Modeldata_2020,
  cols = c(Antal_ansatte, Afkastningsgrad, Likviditetsgrad,
           Soliditetsgrad, Balance),
  names_to = "Variabel",
  values_to = "Vaerdi"
)

ggplot(plotdata, aes(x = Laanesvar, y = Vaerdi)) +
  stat_summary(fun = mean, geom = "col") +
  facet_wrap(~ Variabel, scales = "free_y", ncol = 2) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Er der korrelation mellem vores udvalgte variable?----------------------------.

korrelation <- cor(Modeldata_2020[c(
  "Antal_ansatte",
  "Afkastningsgrad",
  "Likviditetsgrad",
  "Soliditetsgrad",
  "Balance"
)])

round(korrelation, 2)

korrelation2 <- cor(Modeldata_2020[c(
  "Antal_ansatte",
  "Afkastningsgrad",
  "Likviditetsgrad",
  "Soliditetsgrad",
  "Balance"
)], method = "spearman")

round(korrelation2, 2)

cor(log(Modeldata_2020$Balance), Modeldata_2020$Soliditetsgrad)

# CLM model logit ==============================================================.

clm1 <- clm(Laanesvar ~ log(Antal_ansatte) + Afkastningsgrad + log(Balance) + log(Likviditetsgrad) + Soliditetsgrad,
            data = Modeldata_2020)
summary(clm1) # ***Balance

clm2 <- clm(
  Laanesvar ~ Afkastningsgrad + log(Balance) + log(Likviditetsgrad) + Soliditetsgrad,
  data = Modeldata_2020,
)
summary(clm2) #***Balance

clm3 <- clm(
  Laanesvar ~ log(Balance) + log(Likviditetsgrad) + Soliditetsgrad,
  data = Modeldata_2020,
)
summary(clm3) #***Balance

clm4 <- clm(Laanesvar ~ log(Likviditetsgrad) + Soliditetsgrad,
            data = Modeldata_2020,
)
summary(clm4) #*** På dem begge

clm5 <- clm(Laanesvar ~ log(Balance),
            data = Modeldata_2020,
)
summary(clm5)

# Er der multikolinariet mellem svarmuligheder?

Modeldata_2020 |>
  group_by(Laanesvar) |>
  summarise(
    antal = n(),
    korrelation = round(cor(log(Balance), Soliditetsgrad), 2)
  )
# Der er meget meget få svar i kategorien meget dårlige, det laver rod i resultatet!

# Vi samler til 3 svarmuligheder ===============================================.

Modeldata_2020_3 <- Modeldata_2020

# Gør svarene til tekst så vi kan samle dem
svar <- as.character(Modeldata_2020_3$Laanesvar)
svar[svar == "Meget dårlige"] <- "Dårlige"
svar[svar == "Meget gode"] <- "Gode"

# Gem svarene som en ordnet faktor igen
Modeldata_2020_3$Laanesvar <- factor(
  svar,
  levels = c("Dårlige", "Neutrale", "Gode"),
  ordered = TRUE
)
table(Modeldata_2020_3$Laanesvar)

# NY CLM model logit 3 kategorier ==============================================.

clm6 <- clm(
  Laanesvar ~ log(Balance) +
    log(Likviditetsgrad) +
    Soliditetsgrad,
  data = Modeldata_2020_3
)
summary(clm6)

clm7 <- clm(
  Laanesvar ~ log(Likviditetsgrad) +
    Soliditetsgrad,
  data = Modeldata_2020_3,
)
summary(clm7)

clm8 <- clm(
  Laanesvar ~ log(Balance),
  data = Modeldata_2020_3,
)
summary(clm8)

#Vi for overordnet set sammme resultat med 3 kategorier og 5 kategorirer,
# Så vi holder os til 3

# Hvilken test er bedst? clm8 eller clm7?

AIC(clm7, clm8) # clm 8 har lavest AIC

# Nominal test med balancen ====================================================.

nominal_test(clm8) 

# Ikke statistisk belæg for, at sammenhængen mellem balance og lånesvar er forskellig ved de to svargrænser. 
# Vi beholder derfor clm8 med én fælles oddsratio.

# Oddsratio ====================================================================.

beta <- coef(clm8)["log(Balance)"]
round(2^beta, 2)

# oddsratio er 2,65. Det betyder, at en virksomhed med fx 10 mio. kr. i balance 
# ifølge modellen har 2,65 gange så høje odds for at svare “Gode” frem for 
# “Neutrale” eller “Dårlige” som en virksomhed med 5 mio. kr. i balance.

# Find 1. kvartil, median og 3. kvartil for balance
balancevaerdier <- quantile(
  Modeldata_2020_3$Balance,
  probs = c(0.25, 0.50, 0.75)
)

# Lav en række for hver balance, som modellen skal regne på
nye_virksomheder <- data.frame(
  Balance = balancevaerdier
)

# Beregn sandsynligheden for Dårlige, Neutrale og Gode.
forudsigelse <- predict(clm8, newdata = nye_virksomheder, type = "prob")
sandsynligheder <- forudsigelse$fit

# Gør sandsynlighederne til procent og afrund til én decimal.
procent <- round(sandsynligheder * 100, 1)

# Saml balancen i mio. kr. og de tre procenter i en tabel.
resultat <- data.frame(
  Balance_mio = nye_virksomheder$Balance / 1000,
  procent
)

resultat

# 3.3 Plot af udvalgt variabel =================================================

library(ggplot2)

# Beregn gennemsnitlig log-balance for hver svargruppe
balance_pr_gruppe <- aggregate(
  log(Balance) ~ Laanesvar,
  data = Modeldata_2020_3,
  FUN = mean
)

names(balance_pr_gruppe)[2] <- "Log_balance"

ggplot(balance_pr_gruppe, aes(x = Laanesvar, y = Log_balance)) +
  geom_col(width = 0.50, fill = "#197A69") +
  geom_text(
    aes(label = formatC(
      Log_balance,
      digits = 1,
      format = "f",
      decimal.mark = ","
    )),
    vjust = -0.5
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Højere balance ved de gode vurderinger af lånemuligheder",
    x = "Vurdering af lånemulighederne",
    y = "Gennemsnitlig log-balance i 2020",
    caption = paste0(
      "Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv\n",
      "Fiktivt spørgeskema. Egne beregninger."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(t = 16, r = 20, b = 16, l = 20),
    plot.title = element_text(face = "bold", margin = margin(b = 10)),
    axis.title.x = element_text(margin = margin(t = 8)),
    plot.caption = element_text(
      hjust = 0,
      colour = "grey35",
      margin = margin(t = 12)
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
)

# 3.1 Svarfordeling i det behandlede datasæt ====================================

library(ggplot2)

# Tæl svarene i de tre kategorier
svarfordeling <- as.data.frame(table(Modeldata_2020_3$Laanesvar))
names(svarfordeling) <- c("Laanesvar", "Antal")

# Beregn andelen i hver kategori
svarfordeling$Procent <- 100 * svarfordeling$Antal / sum(svarfordeling$Antal)

# Lav søjlediagrammet
ggplot(svarfordeling, aes(x = Laanesvar, y = Procent)) +
  geom_col(width = 0.50, fill = "#197A69") +
  geom_text(
    aes(label = paste0(
      formatC(Procent, digits = 0, format = "f", decimal.mark = ","),
      " %"
    )),
    vjust = -0.5
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Flest virksomheder vurderer lånemulighederne som gode",
    subtitle = paste(
      format(sum(svarfordeling$Antal), big.mark = ".", trim = TRUE),
      "besvarelser"
    ),
    x = "Vurdering af lånemulighederne",
    y = "Andel af besvarelser (%)",
    caption = paste0(
      "Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv\n",
      "Fiktivt spørgeskema. Egne beregninger."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(
      hjust = 0,
      colour = "grey35",
      margin = margin(t = 12)
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
)
