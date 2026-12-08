
### Indlæs filen og hent pakker
library(readr)
boligsiden <- read_csv("~/Downloads/boligsiden.csv")
View(boligsiden)


### Opgave 1.1 – find data
# Data på ejendomme til salg i opgave 1 er fremkommet via webscapping af boligsiden.dk. Der ligger en csv-
# fil i mappen med OLA-opgaven. Her er to billeder fra boligsiden.dk. Find de to rækker i csv-filen, som
# matcher de to huse.

# Fjern række med fuld na
bolig_ren <- boligsiden[-1, ]

#Find de to boliger 
bolig_ren[bolig_ren$vej == "tousvej",]
bolig_ren[bolig_ren$vej == "egevej" & bolig_ren$vejnr == 20,]

#Udvælg to boliger med sample
bolig_ren[sample(nrow(bolig_ren), size=2), ]

##---------------------


#Fjerner NA 
bolig_ren[bolig_ren == "NA"] <- NA
bolig_ren <- na.omit(bolig_ren)


#Fix med region og lav dem
find_region <- function(postnr) {
  retval = 0
  if(postnr >= 1000 & postnr <= 2999){
    retval = "hovedstaden"
  } else if (postnr >= 3000 & postnr <= 3699) {
    retval = "sjælland"
  } else if (postnr >= 3700 & postnr <= 3790) {
    retval = "bornholm"
  } else if (postnr >= 4000 & postnr <= 4999) {
    retval = "sydsjælland"
  } else if (postnr >= 5000 & postnr <= 6999) {
    retval = "syddanmark"
  } else if (postnr >= 7000 & postnr <= 7999) {
    retval = "midtjylland"
  } else if (postnr >= 8000 & postnr <= 8999) {
    retval = "aarhus omegn"
  } else if (postnr >= 9000 & postnr <= 9990) {
    retval = "nordjylland"
  } else {
    retval = "NA"
  }
  return(retval)
}

bolig_ren$region <- sapply(bolig_ren$postnr, find_region)


#Samme med alder 
alderBr <- function(opført) {
  retval = 0
  if (opført > 0) {
    retval = 2026 - opført
  } else {
    retval = "NA"
  }
  return(retval)
}

#etabler ny kolonne med alder
bolig_ren$alder <- sapply(bolig_ren$opført, alderBr)


#Kan ikke direkte overføres til numeric, fordi de har skrevet dag. Så skal først renses for dag, derefter konverteres
bolig_ren$liggetid <- gsub("[a-zA-z]", " ", bolig_ren$liggetid)
bolig_ren$liggetid <- as.numeric(bolig_ren$liggetid)

#noget fra timen, dont really know
testRow <- bolig_ren[23,]
View(testRow)

#Skim
library(skimr)
skim(bolig_ren)

#Hent ggplot2
library(ggplot2)


#Der er fejl i tre af boligerne rettes her
bolig_ren$postnr[264] <- as.numeric(bolig_ren$by[264])
bolig_ren$postnr[1740] <- as.numeric(bolig_ren$by[1740])
bolig_ren$postnr[2031] <- as.numeric(bolig_ren$by[2031])

#sætte byen ind rigtig
bolig_ren$by[2031] <- as.character("hilleroed")
bolig_ren$by[1740] <- as.character("kibaek")
bolig_ren$by[264] <- as.character("moeldrup")

#Lav nyt sæt
boligsiden_renSub <- bolig_ren

#Lav dem til numeric
boligsiden_renSub$liggetid <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$liggetid))

# Fjerne punktum fra numeriske værdier - R tror det er komma
boligsiden_renSub$mdudg <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$mdudg))
boligsiden_renSub$kvmpris <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$kvmpris))
boligsiden_renSub$grund <- as.numeric(gsub("[^0-9]", "", boligsiden_renSub$grund))

boligsiden_renSub$pris <- gsub(" kr\\.", "", boligsiden_renSub$pris)

boligsiden_renSub$pris <- gsub("\\.", "", boligsiden_renSub$pris)

boligsiden_renSub$pris <- as.numeric(boligsiden_renSub$pris)

# Lave tal til numeriske værdier m. lapply
num_kol <- c("pris", "postnr", "kvmpris", "mdudg", "grund", "liggetid")
boligsiden_renSub[num_kol] <- lapply(boligsiden_renSub[num_kol], as.numeric)

# Outliers 
summary(boligsiden_renSub) # Se kvartilerne på de forskellige variable

boligsiden_u_ol <- boligsiden_renSub[c(boligsiden_renSub$pris <= 10000000 &
                                         boligsiden_renSub$størrelse <= 300 &
                                         boligsiden_renSub$grund <= 2000 &
                                         boligsiden_renSub$alder <= 100 &
                                         boligsiden_renSub$mdudg <= 10000), ]

#Fjerne outliers, Alder der er en fra 1200 tallet som ville give et skævt billede. Der er også en med meget høj kvm pris

###Opgave 2.1 – Beskrivende statistik
#Lav beskrivende statistik for data på boliger til salg via boligsiden.dk fra opgave 1. Vær opmærksom på,
#hvilke variable I mener kan betragtes som x’er og y i en række af simpel lineære regressioner.
library(scales)

#Plot med pris som y og postnummer
ggplot(boligsiden_u_ol, aes(y = pris, x = postnr)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Postnummer",
       y = "Prisen på boligen",
       title = "Priser på boliger er højest i hovedstadsområdet",
       subtitle = "Boligernes pris falder gradvis, jo længere de ligger fra hovedstadsområdet",
       caption = "Kilde: Boligsiden data & Egne beregniner") +
  scale_y_continuous(limits = c(0, 10000000),
                     breaks = seq(0, 10000000, by = 1000000),
                     labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))


# 2: Hvordan påvirker alder, prisen på boligerne?
ggplot(boligsiden_u_ol, aes(y = pris, x = alder)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Boligens alder",
       y = "Prisen på boligen",
       title = "Prisen på boliger er højest på nyere boliger",
       subtitle = "Boligernes pris falder gradvis, jo ædre boligen bliver",
       caption = "Kilde: Boligsiden data & Egne beregniner") +
  scale_y_continuous(limits = c(0, 10000000),
                     breaks = seq(0, 10000000, by = 1000000),
                     labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))

# 3: Hvordan påvirker prisen, ejerudgiften på boligerne? --> Kan den overhovedet bruges?
ggplot(boligsiden_u_ol, aes(x = pris, y = mdudg)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12, angle = 45),
        axis.title.x = element_text(size = 15, vjust = 6),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Boligens pris",
       y = "Månedlig ejerudgift",
       title = "Ejerudgiften er højest, på boliger med de højeste priser",
       subtitle = "Boligens ejerudgift stiger i takt med, at boligens pris stiger",
       caption = "Kilde: Boligsiden data & Egne beregniner") +
  scale_x_continuous(limits = c(0, 10000000),
                     breaks = seq(0, 10000000, by = 1000000),
                     labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr.")) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))

# 4: Hvordan påvirker postnummer, ejerudgiften på boligerne?
ggplot(boligsiden_u_ol, aes(x = postnr, y = mdudg)) +
  geom_point(alpha = 0.5, color = "pink3") +
  geom_smooth(method = "lm", color = "hotpink4", fill = "grey") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20, face = "bold"),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12, angle = 45),
        axis.title.x = element_text(size = 15, vjust = 6),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic")) +
  labs(x = "Postnummer",
       y = "Månedlig ejerudgift",
       title = "Månedlig ejerudgift på boliger er højest i hovedstadsområdet",
       subtitle = "Ejerudgiften pris falder gradvis, jo længere boligerne ligger fra hovedstadsområdet",
       caption = "Kilde: Boligsiden data & Egne beregniner") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",",
                                           suffix = " kr."))

#Opgave 2.2 - Korrelation
#Hvad er korrelationen mellem m2 og prisen for boliger lagt på boligsiden.dk? Giv en forklaring på begrebet
#korrelation.

# Rette til så man kan regne med tallene i pris da de står i dansk format

bolig_ren$pris <- gsub(" kr\\.", "", bolig_ren$pris)

bolig_ren$pris <- gsub("\\.", "", bolig_ren$pris)

bolig_ren$pris <- as.numeric(bolig_ren$pris)

## kvmpris
bolig_ren$kvmpris <- gsub(" kr\\.", "", bolig_ren$kvmpris)

bolig_ren$kvmpris <- gsub("\\.", "", bolig_ren$kvmpris)

bolig_ren$kvmpris <- as.numeric(bolig_ren$kvmpris)

# Lave subset til at lave cor 
subset_cor <- select(bolig_ren, pris, størrelse)

#Tjekke class. Det var character
class(subset_cor$pris)

# Lave korrelation og den giver 0.2864522
cor(bolig_ren$pris, bolig_ren$størrelse)

# Tjekke de ti første 
head(subset_cor$pris, 10)


#Opgave 2.3 – Simple regressioner
#Lav minimum 5 simple regressioner mellem pris pr. m2 og 5 andre variable i csv-filen fra opgave 1. Giv en
#forklaring på, hvilken af de fem modeller, der bedst forklarer pris pr. m2
#Derudover skal I understøtte jeres 5
#modeller med et bud på om, der er sammenhæng (korrelation) mellem jeres 5 udvalgte variable (hint: lav en
                                                                                             #korrelationsmatrix).

test_lm <- lm(bolig_ren$størrelse ~ bolig_ren$alder, data = bolig_ren)
summary(test_lm)

test_lm <- lm(bolig_ren$kvmpris ~ bolig_ren$størrelse, data = bolig_ren)
summary(test_lm)

test_lm <- lm(bolig_ren$kvmpris ~ bolig_ren$region, data = bolig_ren)
summary(test_lm)

test_lm <- lm(bolig_ren$kvmpris ~ bolig_ren$mdudg, data = bolig_ren)
summary(test_lm)

# Brug filter til at vælge på rækkerne, lidt ligesom select bare med rækker
violvej_sub <- filter(bolig_ren, vej == "violvej")

#Sorter med filter for at vælge specifikke til over værdi
sub_o_2mil <- filter(bolig_ren, pris > 2000000)

#Kombiner flere betingelser 
sub_o_2mil_stor <- filter(bolig_ren, pris > 2000000, værelser > 5)

#arrange med højst pris først
Sub_pris_høj_først <- arrange(bolig_ren, desc(pris))

Sub_pris_høj_sidst <- arrange(bolig_ren, acs(pris))

#Group_by
post_nr_group <- group_by(bolig_ren, by)


#Laver gennemsnit med summarise
summarise(bolig_ren, gennemsnit = mean(pris))


#Laver gennemsnit ud fra de forskellige antal værelser
by_gns <- bolig_ren |> 
  group_by(værelser) |> 
  summarise(gennemsnit = mean(pris))

forskellige_ting_by <- bolig_ren %>%
  group_by(værelser) %>%
  summarise(
    gennemsnit = mean(pris),
    minimum = min(pris),
    maksimum = max(pris),
    antal = n()
  )


#Tæl i tingene
count(bolig_ren, værelser)

library(dplyr)

round(cor(data_sub[, c("log_balance", "log_ansatte", "Soliditetsgrad_2020", "Likviditetsgrad_2020", "Afkastningsgrad_2020", "alder")]), 2)

kvmpris postnummer alder ejerudgift størrelse liggetid

#Opgave 2.4 – Korrelation og lineær regression
#Forklar den teoretiske sammenhæng mellem korrelation og simple lineær regression.