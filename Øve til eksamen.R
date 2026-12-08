


# Øve til eksamen 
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