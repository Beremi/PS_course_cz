# Generováno z CV12/testy_dobre_shody_analyza_zavislosti.ipynb. Upravujte zdrojový notebook.


# # Cvičení 12 — Testy dobré shody a analýza kategoriálních dat
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková
#
# ---

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

set.seed(123)
suppressPackageStartupMessages(library(dplyr))
alpha <- 0.05
cramers_v <- function(tab) {
  tst <- suppressWarnings(chisq.test(tab, correct = FALSE))
  sqrt(unname(tst$statistic) / (sum(tab) * min(nrow(tab) - 1, ncol(tab) - 1)))
}
rr_or_2x2 <- function(tab, conf.level = 0.95) {
  a <- tab[1, 1]
  b <- tab[1, 2]
  c <- tab[2, 1]
  d <- tab[2, 2]
  z <- qnorm(1 - (1 - conf.level) / 2)
  rr <- (a / (a + b)) / (c / (c + d))
  or <- a * d / (b * c)
  se_rr <- sqrt(1 / a - 1 / (a + b) + 1 / c - 1 / (c + d))
  se_or <- sqrt(1 / a + 1 / b + 1 / c + 1 / d)
  data.frame(
    mira = c(
      "RR",
      "OR"
    ),
    odhad = c(
      rr,
      or
    ),
    dolni = exp(log(c(
      rr,
      or
    )) - z * c(
      se_rr,
      se_or
    )),
    horni = exp(log(c(
      rr,
      or
    )) + z * c(
      se_rr,
      se_or
    ))
  )
}

# ## Pearsonův chí-kvadrát test dobré shody
#
# Testujeme $H_0:p_i=p_{i,0}$ pro všechny kategorie proti alternativě, že se alespoň jedna
# pravděpodobnost liší. Statistika je $X^2=\sum_i(O_i-E_i)^2/E_i$ a při vhodné aproximaci má
# chí-kvadrát rozdělení s $k-1-h$ stupni volnosti, kde $h$ parametrů bylo odhadnuto ze stejných dat.
# Kategorie musí být vzájemně se vylučující, pozorování nezávislá a očekávané četnosti musí pokrývat
# celý výběrový prostor. Orientačně nemá být žádná očekávaná četnost pod 1 a nejvýše 20 % pod 5; při
# pochybnostech použijeme předem věcně zdůvodněné sloučení nebo simulaci.

# ukázka viz příklad 1

# ## Dobrá shoda pro nekonečný výběrový prostor
#
# U diskrétního rozdělení spojíme řídký pravý chvost do kategorie „$m$ a více“, aby součet
# modelových pravděpodobností byl jedna. U spojitých dat předem stanovíme intervaly a jejich
# modelové pravděpodobnosti. Pokud parametry rozdělení odhadujeme z testovaných dat, upravíme stupně
# volnosti; hranice zvolené až podle dat mohou měnit nulové rozdělení statistiky. Pro normalitu
# proto obvykle dáváme přednost diagnostickým grafům a zavedeným testům, například
# `nortest::pearson.test()`, s vědomím jejich omezené síly či přecitlivělosti.

# ukázka příklady 2,3,4

# ## Kontingenční tabulky
#
# Kontingenční tabulka shrnuje společné četnosti dvou kategoriálních proměnných. Test nezávislosti
# hodnotí jejich asociaci, nikoli korelaci v číselném smyslu ani kauzalitu. Kauzální závěr vyžaduje
# odpovídající návrh studie a kontrolu zkreslení; samotné „expertní posouzení“ nestačí. Volba řádků
# a sloupců nemění test, ale musí být jasná kvůli podílům a interpretaci.

# ## Vizualizace kontingenční tabulky
#
# Skládané či přilehlé sloupce zobrazují četnosti nebo lépe podmíněné podíly s jasně uvedeným
# jmenovatelem. Mozaikový graf zachovává i velikosti skupin. V R používáme `barplot()` nebo
# `mosaicplot()` a vždy kontrolujeme orientaci tabulky; argument `beside = TRUE` vytváří přilehlé,
# nikoli sloučené sloupce.

# ukázky v příkladech 5,6,7

# ## Síla asociace
#
# Cramérovo $V=\sqrt{X^2/[n\min(r-1,c-1)]}$ leží mezi 0 a 1 a popisuje sílu asociace bez směru. Jeho
# věcnou velikost posuzujeme v kontextu a s ohledem na rozměr tabulky; univerzální hranice jsou
# pouze orientační. Notebook používá lokální funkci `cramers_v()`. Standardizovaná rezidua pomáhají
# určit buňky, které přispívají k odchylce od nezávislosti.

# ukázky v příkladech 5,6,7

# ## Pearsonův test nezávislosti
#
# $H_0$: proměnné jsou v populaci nezávislé. $H_A$: jsou asociované. Očekávané četnosti získáme z
# `chisq.test(kont_tab)$expected`. Pozorování musí být nezávislá a tabulka musí obsahovat četnosti,
# nikoli procenta. Pro kvalitu chí-kvadrát aproximace používáme stejné orientační vodítko jako u
# testu dobré shody; u řídkých tabulek volíme simulovanou nebo exaktní alternativu.

# ## Asociační tabulky
# - jedná se o speciální případ kontingenční tabulky
# - má vždy právě 2 možnosti pro závislou a právě 2 možnosti pro nezávislou proměnnou

# ## Orientace tabulky 2 × 2
#
# Pro výpočet rizik v tomto notebooku dáváme do prvního řádku exponovanou a do druhého neexponovanou
# skupinu; první sloupec značí výskyt jevu. Jde o konvenci výpočetní funkce, nikoli matematicky
# povinný tvar. Expozice i jev musí být před výpočtem jednoznačně definovány.

# ## Relativní riziko a poměr šancí
#
# Relativní riziko $RR$ je poměr pravděpodobností jevu v exponované a neexponované skupině. Poměr
# šancí $OR$ je poměr jejich šancí $p/(1-p)$; nejde o stejnou míru a podobné jsou hlavně u vzácného
# jevu. Obě míry závisejí na orientaci tabulky. Notebook počítá bodové odhady a logaritmické Waldovy
# intervaly transparentně z buněčných četností; při nulových buňkách je nutná exaktní nebo
# korigovaná metoda.

# ### Interpretace relativního rizika
#
# $RR=1$ znamená stejné riziko, $RR>1$ vyšší a $RR<1$ nižší riziko v exponované skupině. Interval
# neobsahující 1 odpovídá zamítnutí nulové hodnoty pro danou intervalovou metodu, ale velikost a
# praktický význam účinku je třeba uvést zvlášť. Riziko lze přímo odhadovat v kohortových a
# experimentálních datech s definovanými jmenovateli; z případově-kontrolní studie jej bez dalších
# informací odhadnout nelze.

# ### Interpretace poměru šancí
#
# $OR=1$ znamená stejné šance, hodnoty nad a pod 1 určují směr asociace podle orientace tabulky. OR
# není „kolikrát vyšší pravděpodobnost“ a při častém jevu se může od RR podstatně lišit.
# `fisher.test()` poskytuje exaktní test a interval pro poměr šancí v tabulce 2 × 2.

# ukázka v příkladu 7

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv12).
#
# Orientační vodítko pro Pearsonovu aproximaci požaduje žádnou očekávanou četnost pod 1 a nejvýše 20
# % pod 5. Nejde o univerzální záruku; při pochybnostech slučujeme předem věcně blízké kategorie
# nebo použijeme simulovanou p-hodnotu.

# ### Úloha 1 — Rodinný stav a vzdělání
#
# | Vzdělání | Svobodný | Ženatý | Rozvedený | Vdovec |
# | --- | ---: | ---: | ---: | ---: |
# | Bez maturity nebo nižší | 18 | 12 | 6 | 3 |
# | S maturitou | 36 | 36 | 9 | 9 |
# | Bakalářské | 21 | 45 | 9 | 9 |
# | Magisterské | 9 | 36 | 3 | 6 |
# | Doktorské | 6 | 21 | 3 | 3 |
#
#
#
# - **a)** Doplňte součty a řádkové podíly.
#
# - **b)** Vykreslete skládaný sloupcový graf a určete Cramérovo $V$.
#
# - **c)** Na hladině 0,05 testujte nezávislost a zkontrolujte očekávané četnosti.

tab_vzdelani <- matrix(
  c(
    18,
    12,
    6,
    3,
    36,
    36,
    9,
    9,
    21,
    45,
    9,
    9,
    9,
    36,
    3,
    6,
    6,
    21,
    3,
    3
  ),
  nrow = 5,
  byrow = TRUE
)
dimnames(tab_vzdelani) <- list(
  vzdelani = c(
    "bez maturity",
    "maturita",
    "Bc.",
    "Mgr.",
    "Ph.D."
  ),
  stav = c(
    "svobodný",
    "ženatý",
    "rozvedený",
    "vdovec"
  )
)
addmargins(tab_vzdelani)
prop.table(tab_vzdelani, 1)
barplot(t(prop.table(tab_vzdelani, 1)), legend.text = TRUE, ylab = "Řádkový podíl")
test_v <- suppressWarnings(chisq.test(tab_vzdelani, correct = FALSE))
test_v$expected
test_v
cramers_v(tab_vzdelani)
round(test_v$stdres, 2)
set.seed(123)
chisq.test(tab_vzdelani, simulate.p.value = TRUE, B = 10000)

# ### Úloha 2 — Pohybová aktivita
#
#
#
# - **a)** Sestavte tabulku aktivity při klasické výuce podle oboru.
#
# - **b)** Zobrazte podíly a určete Cramérovo $V$.
#
# - **c)** Otestujte asociaci a ověřte očekávané četnosti.
#
# - **d)** Pro každý obor určete přesný 95% interval podílu vysoké aktivity.
#
# - **e)** Určete rozdíl těchto podílů včetně 95% intervalu.

pa <- readxl::read_excel("data/data_pa.xlsx", sheet = "pohybova_aktivita")
tab_pa <- table(pa$stud_obor, pa$pa_norm)
addmargins(tab_pa)
prop.table(tab_pa, 1)
barplot(t(prop.table(tab_pa, 1)), legend.text = TRUE, ylab = "Řádkový podíl")
test_pa <- suppressWarnings(chisq.test(tab_pa, correct = FALSE))
test_pa$expected
test_pa
cramers_v(tab_pa)
vysoka <- table(pa$stud_obor, pa$pa_norm == "vysoká")[c("sportovní vědy", "humanitní vědy"), ]
lapply(seq_len(nrow(vysoka)), function(i) binom.test(vysoka[i, "TRUE"], sum(vysoka[i, ]))$conf.int)
prop.test(vysoka[, "TRUE"], rowSums(vysoka), correct = FALSE)

# ### Úloha 3 — Studijní obor a BMI
#
# BMI rozdělte na méně než 25 a nejméně 25.
#
# - **a)** Sestavte asociační tabulku a podíly.
#
# - **b)** Zobrazte asociaci a určete Cramérovo $V$.
#
# - **c)** Otestujte nezávislost.
#
# - **d)** Odhadněte rizika zvýšeného BMI a relativní riziko s 95% intervalem.
#
# - **e)** Odhadněte šance a poměr šancí včetně intervalu.

pa <- pa %>% mutate(bmi = hmotnost / (vyska / 100)^2, zvysene_bmi = bmi >= 25)
tab_bmi <- table(pa$stud_obor, pa$zvysene_bmi)
addmargins(tab_bmi)
prop.table(tab_bmi, 1)
barplot(t(prop.table(tab_bmi, 1)), legend.text = TRUE, ylab = "Řádkový podíl")
test_bmi <- chisq.test(tab_bmi, correct = FALSE)
test_bmi
cramers_v(tab_bmi)
tab_rr <- tab_bmi[c("sportovní vědy", "humanitní vědy"), c("TRUE", "FALSE")]
rr_or_2x2(tab_rr)
fisher.test(tab_rr)$conf.int

# ### Úloha 4 — Baseballové karty
#
# Pozorované četnosti jsou $(50,45,5)$ a tvrzené pravděpodobnosti $(0{,}3,0{,}6,0{,}1)$. Na hladině
# 0,10 testujte shodu a uveďte příspěvky kategorií ke statistice.

o <- c(50, 45, 5)
tst <- chisq.test(o, p = c(.3, .6, .1))
tst
data.frame(
  pozorovane = o,
  ocekavane = tst$expected,
  prispevek = (o - tst$expected)^2 / tst$expected
)

# ### Úloha 5 — Počet šestek
#
# Po 100 hodech třemi kostkami byly četnosti $(54,35,10,1)$. Testujte model $\mathrm{Bin}(3,1/6)$.
# Před testem spojte řídké kategorie dvě a tři.

o <- c(54, 35, 10, 1)
p6 <- dbinom(0:3, 3, 1 / 6)
cbind(o, expected = 100 * p6)
chisq.test(c(o[1:2], sum(o[3:4])), p = c(p6[1:2], sum(p6[3:4])))

# ### Úloha 6 — Poissonův model incidence
#
# Hodnoty 0 až 7 mají četnosti $(15,30,26,18,8,0,2,1)$. Odhadněte $\lambda$, slučte řídký pravý
# chvost a otestujte Poissonův model. Stupně volnosti snižte za odhadnutý parametr.

x <- 0:7
o <- c(15, 30, 26, 18, 8, 0, 2, 1)
n0 <- sum(o)
lambda <- sum(x * o) / n0
os <- c(o[1:3], sum(o[4:8]))
ps <- c(dpois(0:2, lambda), ppois(2, lambda, lower.tail = FALSE))
es <- n0 * ps
x2 <- sum((os - es)^2 / es)
df <- length(os) - 2
data.frame(lambda, X2 = x2, df, p_hodnota = pchisq(x2, df, lower.tail = FALSE))

# ### Úloha 7 — Typ připojení a nízká rychlost
#
# Výsledky měření rychlosti připojení jsou:
#
# | Připojení | Rychlost pod 18 | Rychlost nejméně 18 |
# | --- | ---: | ---: |
# | ADSL | 65 | 65 |
# | SATELIT | 45 | 77 |
#
#
#
# - **a)** Doplňte součty a řádkové podíly.
#
# - **b)** Odhadněte celkový podíl nízké rychlosti.
#
# - **c)** Pro ADSL otestujte $H_0:p=0{,}60$ a uveďte přesný 95% interval.
#
# - **d)** Zobrazte tabulku a určete Cramérovo $V$.
#
# - **e)** Odhadněte rizika nízké rychlosti, relativní riziko a poměr šancí včetně 95% intervalů.
#
# - **f)** Na hladině 0,05 testujte nezávislost typu připojení a kategorie rychlosti. Výsledek
# vyjadřuje asociaci, ne příčinný účinek technologie.

tab_pripojeni <- matrix(c(65, 65, 45, 77),
  nrow = 2, byrow = TRUE,
  dimnames = list(pripojeni = c("ADSL", "SATELIT"), rychlost = c("pod 18", "nejméně 18"))
)
addmargins(tab_pripojeni)
prop.table(tab_pripojeni, 1)
sum(tab_pripojeni[, 1]) / sum(tab_pripojeni)
binom.test(65, 130, p = .60, alternative = "two.sided", conf.level = .95)
mosaicplot(tab_pripojeni, color = TRUE)
cramers_v(tab_pripojeni)
rr_or_2x2(tab_pripojeni)
fisher.test(tab_pripojeni)$conf.int
test_pripojeni <- chisq.test(tab_pripojeni, correct = FALSE)
test_pripojeni$expected
test_pripojeni

# ## Původní ze sbírky
#
# ### Příklad 1 — Spravedlivost hrací kostky
#
# | Počet ok | 1 | 2 | 3 | 4 | 5 | 6 |
# | --- | ---: | ---: | ---: | ---: | ---: | ---: |
# | Četnost | 979 | 1002 | 1015 | 980 | 1040 | 984 |

# H0: Kostka je férová. (tedy všechny pravděpodobnosti jsou 1/6)
# Ha: Kostka není férová. (negace H0)

x <- c(1, 2, 3, 4, 5, 6)
n_obs <- c(979, 1002, 1015, 980, 1040, 984)
p_exp <- c(1 / 6, 1 / 6, 1 / 6, 1 / 6, 1 / 6, 1 / 6)
n_exp <- 6000 * p_exp
n_exp # nutno zkontrolovat předpoklady testu
# Všechny očekávané četnosti jsou větší než 5.

x_obs <- sum(((n_obs - n_exp)^2) / n_exp)
x_obs

p_hodnota <- 1 - pchisq(x_obs, 5)
p_hodnota

# Na hladině významnosti 0,05 nezamítáme HO (p-hodnota viz výstup,
# Pearsonův chí-kvadrát test dobré shody, df = 5).

# ### Příklad 2 — Poissonův model se zadaným parametrem
#
# | Počet poruch | 0 | 1 | 2 | 3 | 4 |
# | --- | ---: | ---: | ---: | ---: | ---: |
# | Četnost | 52 | 48 | 36 | 10 | 4 |

# Úplně specifikovaný test

# H0: Počet poruch během 100 hodin provozu lze modelovat
#     Poissonovým rozdělením s parametrem 1,2.
# Ha: Počet poruch během 100 hodin provozu nelze modelovat
#     Poissonovým rozdělením s parametrem 1,2.

x <- c(0, 1, 2, 3, 4)
n_obs <- c(52, 48, 36, 10, 4)

p_exp <- dpois(x, 1.2)
p_exp[5] <- 1 - sum(p_exp[1:4])
p_exp
sum(p_exp)

n_exp <- 150 * p_exp
n_exp # nutno zkontrolovat předpoklady testu
# 4 z 5 očekávaných četnosti, tj. 80%, jsou větší než 5.

x_obs <- sum(((n_obs - n_exp)^2) / n_exp)
x_obs

p_hodnota <- 1 - pchisq(x_obs, 4)
p_hodnota

# Na hladině významnosti 0,05 nezamítáme HO (p-hodnota viz výstup,
# Chí-kvadrát test nezávislosti, df = 4).

# ### Příklad 3 — Poissonův model s odhadnutým parametrem
#
# | Počet poruch | 0 | 1 | 2 | 3 | 4 |
# | --- | ---: | ---: | ---: | ---: | ---: |
# | Četnost | 52 | 48 | 36 | 10 | 4 |

# Neúplně specifikovaný test

# H0: Počet poruch během 100 hodin provozu lze modelovat
#     Poissonovým rozdělením.
# Ha: Počet poruch během 100 hodin provozu nelze modelovat
#     Poissonovým rozdělením.

x <- c(0, 1, 2, 3, 4)
n_obs <- c(52, 48, 36, 10, 4)

lambda_t <- weighted.mean(x, n_obs) # odhad parametru Poissonova rozdělení
lambda_t

p_exp <- dpois(x, lambda_t)
p_exp[5] <- 1 - sum(p_exp[1:4])
p_exp
sum(p_exp)

n_exp <- 150 * p_exp
n_exp # nutno zkontrolovat předpoklady testu
# 4 z 5 očekávaných četnosti, tj. 80%, jsou větší než 5.

x_obs <- sum(((n_obs - n_exp)^2) / n_exp)
x_obs

p_hodnota <- 1 - pchisq(x_obs, 3)
p_hodnota

# Na hladině významnosti 0,05 nezamítáme HO (p-hodnota viz výstup,
# Chí-kvadrát test nezávislosti, df = 3).

# ### Příklad 4.
# Na dálnici byly v průběhu několika minut měřeny časové odstupy (s) mezi průjezdy jednotlivých
# vozidel. Zjištěné hodnoty těchto odstupů jsou zaznamenány v souboru dalnice.xlsx. Ověřte, zda se
# jedná o data z normálního rozdělení (použijte test dobré shody).

# automatický test dobré shody ze spojitých dat

dalnice <- readxl::read_excel("data/neparametricke_hypotezy.xlsx", sheet = 2)
colnames(dalnice) <- "hodnoty"
head(dalnice)

mu <- mean(dalnice$hodnoty)
sigma <- sd(dalnice$hodnoty)
mu
sigma

# generování hodnot pro osu x
xfit <- seq(from = -20, to = 30, length = 100)
# generování hodnot pro osu y
yfit <- dnorm(xfit, mean = mu, sd = sigma)

hist(dalnice$hodnoty, freq = FALSE, xlim = c(-20, 30))
# do posledního grafu přidání křivky na základě výše vygenerovaných hodnot
lines(xfit, yfit, col = "black", lwd = 2)



# H0: Rozestupy mezi vozidly lze modelovat normálním rozdělením.
# Ha: Rozestupy mezi vozidly nelze modelovat normálním rozdělením.

nortest::pearson.test(dalnice$hodnoty)

# Určení počtu stupňů volnosti
pom <- nortest::pearson.test(dalnice$hodnoty, n.classes = 5)
attributes(pom)

pom$method
pom$n.classes
pom$df
pom$p.value

# Na hladině významnosti 0,05 lze zamítnout HO (p-hodnota << 0,001,
# Chí-kvadrát test dobré shody, df = 12).

# test co už znáte
shapiro.test(dalnice$hodnoty)

# ### Příklady na kontingenční a asociační tabulky
# ### Příklad 5.
# Rozhodněte na základě datového souboru experimentovani-s-telem.xls (Dudová, J. - Experimentování s
# tělem (výsledky průzkumu), 2013. Dostupné online na http://experimentovani-stelem.vyplnto.cz), zda
# existuje souvislost mezi pohlavím respondentů a tím, zda mají tetování. Pro posouzení míry
# kontingence použijte Cramerovo V.

tet <- readxl::read_excel("data/neparametricke_hypotezy.xlsx", sheet = 3)
head(tet)

tet <- tet[, c(6, 10)]
colnames(tet) <- c("pohlavi", "tetovani")
head(tet)

# Preprocessing
# Varianty kat. proměnných (faktorů) je nutné uspořádat a pojmenovat tak,
# jak mají být uspořádány a pojmenovány v kont. tabulce


kont_tab <- table(tet$pohlavi, tet$tetovani)
kont_tab

colnames(kont_tab) <- c("má tetování", "nemá tetování")
kont_tab

# Explorační analýza
prop.table(kont_tab) # sdružené relativní četnosti
prop.table(kont_tab, 1) # řádkové relativní četnosti
prop.table(kont_tab, 2) # sloupcové relativní četnosti

# Vizualizace ve standardním R
# Shlukový sloupcový graf
# srovnejte grafy, který z grafů je pro prezentaci daných dat vhodnější

options(repr.plot.width = 12) # šířka grafů v Jupyteru
par(mfrow = c(1, 2)) # matice grafů 1x2

barplot(t(kont_tab),
  legend = colnames(kont_tab),
  beside = TRUE
)

barplot(kont_tab,
  legend = rownames(kont_tab),
  beside = TRUE
)

# Skládaný sloupcový graf

options(repr.plot.width = 12) # šířka grafů v Jupyteru
par(mfrow = c(1, 2)) # matice grafů 1x2

barplot(t(kont_tab),
  legend = colnames(kont_tab)
)

barplot(kont_tab,
  legend = rownames(kont_tab)
)

# Mozaikový graf

options(repr.plot.width = 8) # šířka grafů v Jupyteru

mosaicplot(t(kont_tab),
  las = 1, # otočení popisků osy y
  color = gray.colors(2)
)

# srovnejte, který z grafů je pro prezentaci daných dat vhodnější
mosaicplot(kont_tab,
  las = 1,
  color = gray.colors(2)
)



# Výpočet Cramerova V ####
cramers_v(kont_tab)

# Test nezávislosti v kontingenční tabulce

# H0: Data jsou nezávislá -> to jestli je jedinec muž nebo žena
# neovlivní jeho pravděpodobnost, že bude mít tetování
# HA: negace H0 (existuje závislost)

pom <- chisq.test(kont_tab)
attributes(pom)

pom$expected # Nutné pro ověření předpokladů
# Všechny očekávané četnosti jsou větší než 5.

pom

# Na hladině významnosti 0,05 lze zamítnout HO (p-hodnota viz výstup,
# Chí-kvadrát test dobré shody, df = 1).
# Pozorovanou závislost lze hodnotit jako slabou (Cramerovo V = 0,121).

# ### Příklad 6 — Spokojenost a místo pracoviště
#
# | Stupeň spokojenosti | Praha | Venkov |
# | --- | ---: | ---: |
# | Velmi spokojen | 15 | 40 |
# | Spíše spokojen | 50 | 130 |
# | Spíše nespokojen | 25 | 10 |
# | Velmi nespokojen | 10 | 20 |

# Nemáme k dispozici datovou matici, tj. kont. tabulku musíme zadat "ručně"
kont_tab <- matrix(c(10, 25, 50, 15, 20, 10, 130, 40),
  nrow = 2, byrow = TRUE
)
rownames(kont_tab) <- c("Praha", "Venkov")
colnames(kont_tab) <- c(
  "velmi nespokojen", "spíše nespokojen",
  "spíše spokojen", "velmi spokojen"
)
kont_tab <- as.table(kont_tab)
kont_tab

# Explorační analýza ####
prop.table(kont_tab) # sdružené relativní četnosti
prop.table(kont_tab, 1) # řádkové relativní četnosti
prop.table(kont_tab, 2) # sloupcové relativní četnosti

# Vizualizace ve standardním R
# Mozaikový graf
mosaicplot(kont_tab,
  las = 1, # otočení popisků osy y o 90
  color = gray.colors(4)
)

# Cramerovo V
cramers_v(kont_tab)

# H0: Mezi spokojenosti v práci a umístěním podniku neexistuje souvislost.
# Ha: Mezi spokojenosti v práci a umístěním podniku existuje souvislost.

# Chí-kvadrát test nezávislosti v kontingenční tabulce ####
pom <- chisq.test(kont_tab)
pom$expected
# Všechny očekávané četnosti jsou větší než 5.

pom

# Na hladině významnosti 0,05 lze zamítnout HO (p-hodnota << 0,001,
# Chí-kvadrát test dobré shody, df = 3).
# Pozorovanou závislost lze hodnotit jako středně silnou (Cramerovo V = 0,296)

# ### Příklad 7. (Asociační tabulka)
# V letech 1965 až 1968 bylo v kohortové studii kardiovaskulárních onemocnění v rámci „Honolulu
# Heart Program“ zahájeno sledování 8 006 mužů, z nichž 7 872 nemělo při zahájení studie v anamnéze
# mrtvici (apoplexii). Z tohoto počtu bylo 3 435 kuřáků a 4 437 nekuřáků. Při jejich sledování po
# dobu 12 let dostalo mrtvici 171 mužů ve skupině kuřáků a 117 mužů ve skupině nekuřáků.
# #### a)
# Zapište zjištěné výsledky do asociační tabulky.

kont_tab <- matrix(c(171, 3264, 117, 4320), nrow = 2, byrow = TRUE)
rownames(kont_tab) <- c("kuřák", "nekuřák")
colnames(kont_tab) <- c("ano", "ne")
kont_tab

# doplnění tabulky absolutních četností
kont_tab_full <- matrix(rep(0, 9), nrow = 3, ncol = 3)
rownames(kont_tab_full) <- c("kuřák", "nekuřák", "sum")
colnames(kont_tab_full) <- c("ano", "ne", "sum")

kont_tab_full[1:2, 1:2] <- kont_tab
kont_tab_full[1:2, 3] <- rowSums(kont_tab)
kont_tab_full[3, 1:2] <- colSums(kont_tab)
kont_tab_full[3, 3] <- sum(kont_tab)
kont_tab_full

# doplnění tabulky relativních četností
kont_tab_rel <- matrix(rep(0, 9), nrow = 3, ncol = 3)
rownames(kont_tab_rel) <- c("kuřák", "nekuřák", "sum")
colnames(kont_tab_rel) <- c("ano", "ne", "sum")

kont_tab_rel[1:2, 1:2] <- prop.table(kont_tab)
kont_tab_rel[1:2, 3] <- rowSums(kont_tab_rel[1:2, 1:2])
kont_tab_rel[3, 1:2] <- colSums(kont_tab_rel[1:2, 1:2])
kont_tab_rel[3, 3] <- sum(kont_tab_rel[1:2, 1:2])
kont_tab_rel

# #### b)
# Na základě vizuálního posouzení odhadněte souvislost kouření na výskyt kardiovaskulárních
# onemocnění.

# Vizualizace mozaikovým grafem v základním R
mosaicplot(kont_tab,
  color = gray.colors(2)
)

# Výpočet Cramerova V ####
cramers_v(kont_tab)

# Dle mozaikového grafu a Cramerova V (0,061) lze souvislost mezi kuřáctvím
# a výskytem apoplexie hodnotit jako velmi slabou.

# #### c)
# Určete absolutní riziko vzniku kardiovaskulárních onemocnění u kuřáků a nekuřáků.

# riziko = pravděpodobnost
kont_tab_full

# Kuřáci
# Kontrola předpokladů
p <- 171 / 3435
p

9 / (p * (1 - p))
# OK (3 435 > 190,3)

# Přesný Clopperův–Pearsonův interval pro riziko u kuřáků
binom.test(x = 171, n = 3435, conf.level = .95)

# Nekuřáci
# Kontrola předpokladů
p <- 117 / 4437
p

9 / p / (1 - p)
# OK (4 437 > 350,6)

# Přesný Clopperův–Pearsonův interval pro riziko u nekuřáků
binom.test(x = 117, n = 4437, conf.level = .95)

# #### d)
# Určete relativní riziko (včetně 95% intervalového odhadu) vzniku kardiovaskulárních onemocnění u
# kuřáků a nekuřáků. Vysvětlete praktický význam zjištěných výsledků.



kont_tab

rr_or_2x2(kont_tab)
fisher.test(kont_tab)$conf.int

# #### e)
# Určete absolutní šance vzniku kardiovaskulárních onemocnění u kuřáků a nekuřáků.

riziko_kuraci <- 171 / 3435
riziko_nekuraci <- 117 / 4437
sance_kuraci <- riziko_kuraci / (1 - riziko_kuraci)
sance_nekuraci <- riziko_nekuraci / (1 - riziko_nekuraci)
data.frame(
  skupina = c("kuřáci", "nekuřáci"), riziko = c(riziko_kuraci, riziko_nekuraci),
  sance = c(sance_kuraci, sance_nekuraci), sance_na_1000 = 1000 * c(sance_kuraci, sance_nekuraci)
)

#  #### f)
#  Určete relativní šance vzniku kardiovaskulárních onemocnění u kuřáků.

# Poměr šancí kuřáci / nekuřáci a jeho interval
rr_or_2x2(kont_tab)[2, ]
fisher.test(kont_tab)$conf.int

# #### g)
# Rozhodněte na hladině významnosti 0,05 o závislosti výskytu kardiovaskulárních chorob na kouření.

# Pearsonův chí-kvadrát test nezávislosti
# H0: kouření a výskyt apoplexie jsou nezávislé.
# HA: proměnné jsou asociované.
pom <- chisq.test(kont_tab, correct = FALSE)
pom$expected
pom

pom

cramers_v(kont_tab)

# Na hladině významnosti 0,05 lze zamítnout HO (p-hodnota << 0,001,
# Chí-kvadrát test dobré shody,
# df = 1). Pozorovanou závislost lze hodnotit jako velmi slabou
# (Cramerovo V = 0,061).
