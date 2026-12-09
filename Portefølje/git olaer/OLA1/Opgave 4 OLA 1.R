# =============================================================================
# OLA 1: Opgave 4 - Dataframes
# =============================================================================
library(tidyr)

#### --- Opgave 4.1: Månedlige observationer --- ####
set.seed(1)  # Samme tilfældige tal hver gang

Klasser <- rep(LETTERS[1:4], each = 9)                          # 9 A'er, 9 B'er osv.
Uger    <- rep(seq(1, 9), times = 4)                            # 1-9 gentaget 4 gange
Score   <- sample(c(0, 2, 4, 7, 10, 12), size = 36, replace = TRUE)  # tilfældige karakterer

df <- data.frame(Klasse = Klasser, Uge = Uger, Score = Score)
df

#### --- Opgave 4.2: Kvartalsvise observationer --- ####
# Tom dataframe med samme kolonnenavne som i 4.1
kvt_df <- data.frame(Klasse = character(), Uge = numeric(), Score = numeric())

for (i in 1:nrow(df)) {         # i tæller fra række 1 til 36
  if (i %% 3 == 0) {            # hver 3. række (resten ved division med 3 er 0)
    gns <- round(mean(df$Score[(i-2):i]), 1)   # gennemsnit af de seneste 3 rækker
    ny_raekke <- data.frame(Klasse = df$Klasse[i],
                            Uge = df$Uge[i],
                            Score = gns)
    kvt_df <- rbind(kvt_df, ny_raekke)         # tilføj rækken til den nye dataframe
  }
}
kvt_df   # 12 rækker: 4 klasser x 3 kvartaler

#### --- Opgave 4.3: Pivot --- ####
# Klasserne bliver til kolonner, og Score bliver værdierne
kvt_wide <- pivot_wider(kvt_df, names_from = Klasse, values_from = Score)
kvt_wide
