# ============================================================
# EKSAMENSØVELSE: Lineær regression (ISL kap. 3) og CLM (OLA5 opg. 3)
# Kør linje for linje. Svarene står i kommentarerne under hver opgave.
# Kræver at du står i chrisrepo-projektet (csv-filen ligger i roden).
# ============================================================

library(dplyr)
library(ordinal)   # clm()
library(ggplot2)

# ============================================================
# DEL 1: LINEÆR REGRESSION I HÅNDEN (ISL kap. 3.1)
# ============================================================
# Lille datasæt, så du kan regne det på papir til eksamen
x <- c(1, 2, 3, 4, 5)
y <- c(2, 4, 5, 4, 5)

# Opgave 1.1: Regn hældning og skæring selv (ISL formel 3.4)
# b1 = sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
# b0 = mean(y) - b1 * mean(x)
b1 <- sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
b0 <- mean(y) - b1 * mean(x)
b1   # 0.6
b0   # 2.2

# Tjek mod R's egen lm()
model <- lm(y ~ x)
coef(model)   # samme tal: 2.2 og 0.6

# Opgave 1.2: Lav modellens gæt (fitted values) og residualer
y_hat <- b0 + b1 * x        # 2.8 3.4 4.0 4.6 5.2
residualer <- y - y_hat     # -0.8 0.6 1.0 -0.6 -0.2
all.equal(residualer, unname(resid(model)))   # TRUE

# Opgave 1.3: RSS, TSS og R2
# RSS = det modellen IKKE forklarer (residualerne i anden, lagt sammen)
# TSS = den samlede variation i y omkring gennemsnittet
rss <- sum(residualer^2)               # 2.4
tss <- sum((y - mean(y))^2)            # 6
r2  <- 1 - rss / tss                   # 0.6
r2
summary(model)$r.squared               # 0.6, samme tal

# Ved simpel regression (én x) er R2 = korrelationen i anden
cor(x, y)^2                            # 0.6

# Opgave 1.4: RSE (residual standard error, ISL 3.15)
# "Hvor meget rammer modellen typisk ved siden af?"
rse <- sqrt(rss / (length(y) - 2))     # n - 2, fordi vi har estimeret b0 og b1
rse
summary(model)$sigma                   # samme tal

# Plot: punkter, linje og residualer som lodrette streger
ggplot(data.frame(x, y, y_hat), aes(x = x, y = y)) +
  geom_point(size = 3) +
  geom_line(aes(y = y_hat), color = "hotpink") +
  geom_segment(aes(xend = x, yend = y_hat), linetype = "dashed") +
  labs(title = "Residualerne er de stiplede streger. RSS = summen af dem i anden") +
  theme_minimal()


# ============================================================
# DEL 2: INDLÆS OLA5-DATA (samme som "Ola 5 opgave 3.R")
# ============================================================
data <- read.csv2("regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
                  fileEncoding = "UTF-8-BOM",
                  check.names = FALSE)

# Reparér æ, ø og å (filen er gemt med Mac-tegnsæt)
ret_tegn <- function(x) {
  y <- iconv(x, from = "UTF-8", to = "MACINTOSH")
  Encoding(y) <- "latin1"
  enc2utf8(y)
}
names(data) <- ret_tegn(names(data))
data <- data |> mutate(across(where(is.character), ret_tegn))

names(data)[1] <- "svar"

# Samme kolonner og samme rensning som i "Ola 5 opgave 3.R",
# så antallet af virksomheder (og dermed tallene) bliver det samme
df <- data |>
  select(svar,
         balance     = `Balance 2020 (1.000 kr)`,
         afkast20    = `Afkastningsgrad 2020 (%)`,
         afkast19    = `Afkastningsgrad 2019 (%)`,
         afkast16    = `Afkastningsgrad 2016 (%)`,
         soliditet   = `Soliditetsgrad 2020 (%)`,
         ansatte     = `Antal ansatte Cvr-nr.`,
         likviditet  = `Likviditetsgrad 2020 (%)`,
         egenkapital = `Egenkapital 2020 (1.000 kr)`,
         ek_forrent  = `Egenkapital forrentning 2020 (%)`,
         etab_dato   = Etableringsdato,
         branchekode = `Branchekode primær`,
         kortfristet_gæld = `Kortfristet gæld 2020 (1.000 kr)`,
         langfristet_gæld = `Langfristet gæld 2020 (1.000 kr)`)

df[df$svar == "Dårlig", "svar"] <- "Dårlige"   # stavefejl i data
df[is.na(df$langfristet_gæld), "langfristet_gæld"] <- 0
df <- na.omit(df)
df <- df[df$svar != "Ved ikke", ]
nrow(df)   # 4358 virksomheder


# ============================================================
# DEL 3: LINEÆR REGRESSION PÅ RIGTIGE DATA
# ============================================================
# Opgave 3.1: Forklarer størrelse (log balance) soliditetsgraden?
lm_sol <- lm(soliditet ~ log(balance), data = df)
summary(lm_sol)
# Hældning ca. 1.37: når log(balance) stiger med 1 (balancen ca. x2,7),
# stiger soliditeten med ca. 1,4 procentpoint.
# p-værdien er meget lille, men R2 er kun ca. 0.014 (1,4 %).
# POINTE til eksamen: signifikant betyder IKKE at modellen forklarer meget.
# Med 4.000+ observationer bliver selv små effekter signifikante.

# Opgave 3.2: Regn RSS, TSS og R2 selv og tjek mod summary()
rss_sol <- sum(resid(lm_sol)^2)
tss_sol <- sum((df$soliditet - mean(df$soliditet))^2)
1 - rss_sol / tss_sol
summary(lm_sol)$r.squared


# ============================================================
# DEL 4: CUMULATIVE LINK MODEL (CLM)
# ============================================================
# Svaret er ORDINALT: der er en rækkefølge, men afstanden mellem
# "Dårlige" og "Neutrale" er ikke nødvendigvis den samme som mellem
# "Gode" og "Meget gode". Derfor ikke lm(), men clm().

df$svar <- factor(df$svar,
                  levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
                  ordered = TRUE)
table(df$svar)

endelig_clm <- clm(svar ~ log(balance), data = df)
summary(endelig_clm)
# log(balance) ca. 0.976 (positiv = større virksomheder svarer mere positivt)
# Tærskler: 4.82 | 6.65 | 8.19 | 10.81

# Opgave 4.1: Odds-ratio
beta <- coef(endelig_clm)["log(balance)"]
exp(beta)   # ca. 2.65: oddsene for et mere positivt svar x2,65 når log(balance) +1
2^beta      # ca. 1.97: når balancen FORDOBLES, ca. dobbelt så store odds
10^beta     # ca. 9.46: når balancen TIDOBLES

# Opgave 4.2: Regn sandsynlighederne i hånden for en virksomhed med 5 mio. kr.
# Modellen: P(svar <= kategori j) = plogis(tærskel_j - beta * log(balance))
taerskler <- coef(endelig_clm)[1:4]
placering <- beta * log(5000)            # 5000, fordi data er i 1.000 kr.
kum <- plogis(taerskler - placering)     # kumulative sandsynligheder
sands <- c(kum[1], diff(kum), 1 - kum[4])
names(sands) <- levels(df$svar)
round(sands * 100, 1)   # 3.0 13.0 31.1 45.3 7.6

# Tjek: predict() giver det samme
predict(endelig_clm, newdata = data.frame(balance = 5000), type = "prob")$fit

# Opgave 4.3: Er modellen bedre end ingenting? (likelihood ratio test)
nul_model <- clm(svar ~ 1, data = df)
anova(nul_model, endelig_clm)   # p < 2.2e-16: log(balance) hjælper klart
AIC(nul_model, endelig_clm)     # lavere AIC er bedre: 11386 -> 9562

# Opgave 4.4: Hjælper soliditet, når balance allerede er med?
clm_sol <- clm(svar ~ log(balance) + soliditet, data = df)
summary(clm_sol)                # soliditet p ca. 0.30, ikke signifikant
anova(endelig_clm, clm_sol)     # p ca. 0.30, AIC stiger en smule -> drop den


# ============================================================
# DEL 5: LIVE-ÆNDRINGER (prøv dem selv, svar i kommentaren)
# ============================================================

# 5.1 "Forudsig for en virksomhed med 50 mio. kr. i balance"
predict(endelig_clm, newdata = data.frame(balance = 50000), type = "prob")$fit
# Husk: 50 mio. kr. = 50000, fordi data er i 1.000 kr.

# 5.2 "Hvilket svar gætter modellen på?" -> type = "class"
predict(endelig_clm, newdata = data.frame(balance = c(1000, 5000, 100000)), type = "class")$fit
# 1 mio: Dårlige, 5 mio: Gode, 100 mio: Meget gode

# 5.3 "Skift logit ud med probit"
clm_probit <- clm(svar ~ log(balance), data = df, link = "probit")
coef(clm_probit)                 # andre tal (andre skala), samme fortegn
AIC(endelig_clm, clm_probit)     # probit lidt lavere AIC (9533 mod 9562)
# Tolkning: logit giver odds-ratio, som er nemmere at forklare. Derfor logit.

# 5.4 "Brug ansatte i stedet for balance"
clm_ans <- clm(svar ~ log(ansatte), data = df)
AIC(endelig_clm, clm_ans)
cor(log(df$balance), log(df$ansatte))   # ca. 0.86: måler næsten det samme (multikollinearitet)

# 5.5 "Hvad hvis du ikke logger balance?"
# clm(svar ~ balance, data = df)
# Kan give advarsler om konvergens, fordi balance spænder fra få tusind til millioner.
# log() trækker de store værdier ind og gør sammenhængen mere lineær.

# 5.6 "Hvad hvis rækkefølgen i factor() er vendt om?"
# Så skifter beta fortegn (bliver negativ), men konklusionen er den samme.
