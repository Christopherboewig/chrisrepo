# Eksaminatorspørgsmål: lineær regression og CLM

Træn sådan her: læs spørgsmålet højt, svar højt i 30 sekunder, og fold så svaret ud. Koden til alle tal ligger i `Øvelse regression og CLM.R` i samme mappe.

## A. Lineær regression (ISL kap. 3, OLA2)

**1. Hvad er RSS?**
<details><summary>Svar</summary>
Residual Sum of Squares. Summen af residualerne i anden: `sum((y - y_hat)^2)`. Det er den variation, modellen ikke kan forklare. Mindste kvadraters metode vælger netop den linje, der gør RSS mindst mulig.
</details>

**2. Hvad er TSS?**
<details><summary>Svar</summary>
Total Sum of Squares. `sum((y - mean(y))^2)`. Den samlede variation i y, før vi har en model. Svarer til at gætte på gennemsnittet hver gang.
</details>

**3. Hvordan hænger R² sammen med RSS og TSS?**
<details><summary>Svar</summary>
`R2 = 1 - RSS/TSS`. Andelen af variationen i y, som modellen forklarer. Ligger mellem 0 og 1. Ved simpel regression er R² = korrelationen i anden. I OLA2 regnede vi den selv og tjekkede mod `summary(model)$r.squared`.
</details>

**4. Kan en variabel være signifikant og stadig have lav R²?**
<details><summary>Svar</summary>
Ja. `lm(soliditet ~ log(balance))` har p ≈ 1e-15, men R² ≈ 0,014. Med 4.358 virksomheder bliver selv en lille effekt signifikant. Signifikans siger "effekten er nok ikke 0", R² siger "hvor meget forklarer den".
</details>

**5. Hvad er RSE, og hvorfor dividerer man med n − 2?**
<details><summary>Svar</summary>
Residual Standard Error = `sqrt(RSS/(n-2))`. Hvor meget modellen typisk rammer ved siden af, i y's enhed. n − 2 fordi vi har brugt data til at estimere to parametre (skæring og hældning).
</details>

**6. Hvorfor logger I balancen?**
<details><summary>Svar</summary>
Balancen er meget skæv (få kæmpe virksomheder). log() trækker de store værdier ind, så sammenhængen bliver mere lineær, og ekstreme virksomheder ikke styrer linjen. Tolkningen bliver procentvis: "når balancen fordobles".
</details>

## B. Cumulative Link Model (OLA5 opg. 3)

**7. Hvorfor ikke bare lm() på svaret?**
<details><summary>Svar</summary>
Svaret er ordinalt: der er en rækkefølge, men vi ved ikke, at afstanden mellem "Dårlige" og "Neutrale" er den samme som mellem "Gode" og "Meget gode". lm() ville kræve, at vi gav kategorierne tal 1-5 og antog lige store afstande. Den kan også forudsige 5,7 eller −1, som ikke findes.
</details>

**8. Hvad er tærsklerne?**
<details><summary>Svar</summary>
Fire skæringspunkter (4,82 | 6,65 | 8,19 | 10,81), som deler en skjult skala op i fem svar. Fem kategorier giver fire tærskler. En virksomheds placering er `beta * log(balance)`. Ligger den over 8,19 og under 10,81, er "Gode" det mest sandsynlige svar.
</details>

**9. Fortolk koefficienten 0,976 for log(balance).**
<details><summary>Svar</summary>
Positiv: større virksomheder ser mere positivt på lånemulighederne. `exp(0,976) ≈ 2,65`: oddsene for et mere positivt svar bliver 2,65 gange så store, når log(balance) stiger med 1. Mere intuitivt: `2^0,976 ≈ 1,97`, så når balancen fordobles, bliver oddsene næsten fordoblet.
</details>

**10. Regn sandsynligheden for "Gode" for en virksomhed med 5 mio. kr.**
<details><summary>Svar</summary>
Placering = 0,976 · log(5000) ≈ 8,31. Kumulative: `plogis(tærskel - 8,31)`. P(Gode) = P(≤ Gode) − P(≤ Neutrale) ≈ 45 %. Samme som `predict(..., type = "prob")`.
</details>

**11. Hvordan ved I, at modellen er bedre end ingenting?**
<details><summary>Svar</summary>
Likelihood ratio test mod en nulmodel `clm(svar ~ 1)` med `anova()`. p < 2,2e-16, og AIC falder fra 11.386 til 9.562.
</details>

**12. Hvorfor kun log(balance) i den endelige model?**
<details><summary>Svar</summary>
Vi prøvede flere (soliditet, likviditet, afkast, ansatte, alder). Når balancen er med, er soliditet ikke signifikant (p ≈ 0,30), og AIC stiger. Ansatte og balance har korrelation ≈ 0,86 (log), så de måler næsten det samme (multikollinearitet). Balance gav lavest AIC alene. Et simpelt modelvalg er også nemmere at formidle.
</details>

**13. Hvad er proportional odds-antagelsen?**
<details><summary>Svar</summary>
At log(balance) har samme effekt (samme beta) ved alle fire tærskler. Det er derfor modellen kun har én koefficient. Kan testes med `nominal_test(model)` i ordinal-pakken.
</details>

**14. Hvorfor fjerner I "Ved ikke"?**
<details><summary>Svar</summary>
Den passer ikke ind i rækkefølgen fra meget dårlige til meget gode. Det fjerner 46 rækker. Alternativ: analysere dem for sig.
</details>

## C. Live-ændringer i koden

Eksaminator beder dig ændre noget mens de ser på. Øv dig i at gøre det uden at kigge.

| Opgave | Hvad du skriver | Hvad du siger |
|---|---|---|
| Forudsig for 50 mio. kr. | `predict(endelig_clm, newdata = data.frame(balance = 50000), type = "prob")` | 50000 fordi data er i 1.000 kr. Ca. 48 % Gode, 44 % Meget gode |
| Hvilket svar gætter modellen? | `type = "class"` i stedet for `"prob"` | 1 mio: Dårlige, 5 mio: Gode, 100 mio: Meget gode |
| Skift til probit | `clm(..., link = "probit")` | Andre tal men samme fortegn. AIC lidt lavere, men logit giver odds-ratio, som er nemmere at forklare |
| Brug ansatte i stedet | `clm(svar ~ log(ansatte), data = df)` | AIC højere (10.284 mod 9.562), så balance er bedst |
| Tilføj soliditet | `+ soliditet` og `anova(gammel, ny)` | Ikke signifikant, AIC stiger, så den ryger ud |
| Fjern log | `clm(svar ~ balance, ...)` | Kan give konvergensadvarsler. Skæv variabel, derfor log |
| Vend rækkefølgen i factor() | Byt om på `levels` | Beta skifter fortegn, konklusionen er den samme |
| Regn R² selv i OLA2 | `1 - sum(resid(m)^2) / sum((y - mean(y))^2)` | Tjek mod `summary(m)$r.squared` |
| Lav et residualplot | `plot(fitted(m), resid(m)); abline(h = 0)` | Vi leder efter mønstre. Ingen mønstre = lineær model passer |

## Ting du skal kunne sige uden at tøve

- Fem kategorier, fire tærskler, én beta.
- Data er i 1.000 kr., så 5 mio. kr. = 5000.
- `2^beta` = effekten af en fordobling af balancen.
- R² = 1 − RSS/TSS.
- Signifikant ≠ stor effekt.
