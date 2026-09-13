# Generováno z CV10/dvou_vyberove_testy.ipynb. Upravujte zdrojový notebook.


# # Cvičení 10 — Dvouvýběrové a párové testy
#
# Michal Béreš, Martina Litschmannová
#
# ---

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

set.seed(123)
suppressPackageStartupMessages(library(dplyr))
alpha <- 0.05

#
# ## 1. Párová vs. dvouvýběrová data
# - Párová data označují data, která jsou vztažena k dvěma měřením stejných entit -> datové sloupce
# jsou závislé.
# - Pokud jsou nezávislé, jedná se o dvouvýběrový test.
# - Pro párová data napočítáme rozdíl mezi sloupci (případně jinou funkci dle zadání) a použijeme
# jednovýběrové testy na tento rozdíl.

# ### Příklady párových dat:
# - měření žárovek při dvou různých teplotách (pokud každý kus je měřen dvakrát - při teplotě 1 a
# teplotě 2)
#     - zde pozor, může se stát, že jsou testy např. destruktivní a nelze měřit dvakrát stejnou
# entitu (výrobek). Potom bychom uvažovali dva nezávislé výběry, každý pro jeden typ měření ->
# nezávislé datové sloupce -> dvouvýběrové testy
# - měření hodnot v krvi pacienta před a po podání léčiva
#     - opět pozor na například testování léků ve dvou skupinách (placebo/skutečný lék) -> dvě
# nezávislé skupiny -> dvouvýběrové testy

# ### Obecné zásady
#
# Párování a nezávislost určuje návrh studie, nelze je otestovat z hodnot samotných. U párových dat
# analyzujeme rozdíly uvnitř dvojic a předpoklady posuzujeme pro tyto rozdíly. U nezávislých skupin
# posuzujeme rozdělení v obou skupinách. Metodu nevolíme automaticky podle předběžného testu
# normality či rozptylů; vycházíme z cílového parametru, návrhu, grafů a robustnosti postupu.

# ---

# ## 2. Přehled testů/konstrukcí IO

# ## I. Dvouvýběrové testy/IO - rozdíl měr polohy

# vyrobíme si testovací data - tak je lze použít všude
data1 <- rnorm(n = 30, mean = 105, sd = 10)
data2 <- rnorm(n = 30, mean = 100, sd = 10)
boxplot(data1, data2)

# ### Studentův t-test pro dva nezávislé výběry
#
# Testuje $H_0:\mu_1-\mu_2=a$. Předpokládá nezávislost uvnitř i mezi skupinami, normalitu v obou
# populacích a shodné rozptyly; v R používá `var.equal = TRUE`. Shodu rozptylů je vhodné zdůvodnit
# návrhem a daty, nikoli pouze předběžným testem.

# H0: mu1 - mu2 = 2
# HA: mu1 - mu2 != 2

t.test(
  x = data1, y = data2, mu = 2, alternative = "two.sided",
  var.equal = TRUE, conf.level = 0.95
)

# H0: mu1 - mu2 = 2
# HA: mu1 - mu2 > 2

t.test(
  x = data1, y = data2, mu = 2, alternative = "greater",
  var.equal = TRUE, conf.level = 0.95
)

# H0: mu1 - mu2 = 2
# HA: mu1 - mu2 < 2

t.test(
  x = data1, y = data2, mu = 2, alternative = "less",
  var.equal = TRUE, conf.level = 0.95
)

# ### Welchův t-test
#
# Welchův test rovněž testuje $H_0:\mu_1-\mu_2=a$, ale nevyžaduje shodné rozptyly. Předpokládá
# nezávislé výběry a pro malá $n$ přibližnou normalitu; v R jde o výchozí `t.test(..., var.equal =
# FALSE)`. Je bezpečnou výchozí volbou pro nezávislé skupiny.

# H0: mu1 - mu2 = 2
# HA: mu1 - mu2 != 2

t.test(
  x = data1, y = data2, mu = 2, alternative = "two.sided",
  var.equal = FALSE, conf.level = 0.95
)

# H0: mu1 - mu2 = 2
# HA: mu1 - mu2 > 2

t.test(
  x = data1, y = data2, mu = 2, alternative = "greater",
  var.equal = FALSE, conf.level = 0.95
)

# H0: mu1 - mu2 = 2
# HA: mu1 - mu2 < 2

t.test(
  x = data1, y = data2, mu = 2, alternative = "less",
  var.equal = FALSE, conf.level = 0.95
)

# ### Mannův–Whitneyův test
#
# Test založený na pořadích porovnává rozdělení dvou nezávislých skupin. Při spojitých rozděleních
# testuje pravděpodobnostní převahu; výklad jako čistý posun polohy a interval Hodgesova–Lehmannova
# posunu vyžaduje obdobný tvar rozdělení. Obecně netestuje rozdíl mediánů.

# H0: X0.5,1 - X0.5,2 = 2
# HA: X0.5,1 - X0.5,2 != 2

wilcox.test(
  x = data1, y = data2, mu = 2, alternative = "two.sided",
  conf.level = 0.95, conf.int = TRUE
)

# H0: X0.5,1 - X0.5,2 = 2
# HA: X0.5,1 - X0.5,2 > 2

wilcox.test(
  x = data1, y = data2, mu = 2, alternative = "greater",
  conf.level = 0.95, conf.int = TRUE
)

# H0: X0.5,1 - X0.5,2 = 2
# HA: X0.5,1 - X0.5,2 < 2

wilcox.test(
  x = data1, y = data2, mu = 2, alternative = "less",
  conf.level = 0.95, conf.int = TRUE
)

# ## II. Dvouvýběrové testy/IO - podíl rozptylů
# ### a) F-test
# - Testuje/odhaduje podíl rozptylů: $H_0: \sigma^2_{1} / \sigma^2_{2} = a$
# - požadavky:
#     - normalita dat
#     - nezávislost výběrů

# H0: sigma1^2/sigma2^2 = 1
# H0: sigma1^2/sigma2^2 != 1

var.test(
  x = data1, y = data2, ratio = 1, alternative = "two.sided",
  conf.level = 0.95
)

# H0: sigma1^2/sigma2^2 = 1
# H0: sigma1^2/sigma2^2 > 1

var.test(
  x = data1, y = data2, ratio = 1, alternative = "greater",
  conf.level = 0.95
)

# H0: sigma1^2/sigma2^2 = 1
# H0: sigma1^2/sigma2^2 < 1

var.test(
  x = data1, y = data2, ratio = 1, alternative = "less",
  conf.level = 0.95
)

# ### Leveneův test
#
# Testuje shodu skupinových rozptylů. Vyžaduje nezávislá pozorování a skupinovou proměnnou; jeho
# robustní mediánová varianta je méně citlivá k nenormalitě. Výsledek předběžného testu nemá
# mechanicky rozhodovat mezi Studentovým a Welchovým testem. V notebooku používáme
# `rstatix::levene_test()`.

# vyrobíme data ve standardním datovém formátu

data1_df <- as.data.frame(data1)
data1_df$typ <- "d1"
colnames(data1_df) <- c("data", "typ")

data2_df <- as.data.frame(data2)
data2_df$typ <- "d2"
colnames(data2_df) <- c("data", "typ")

data <- rbind(data1_df, data2_df)
data$typ <- as.factor(data$typ)

head(data)

# H0: sigma1^2 = sigma2^2
# HA: sigma1^2 != sigma2^2

rstatix::levene_test(data, data ~ typ)

# ## Rozdíl dvou pravděpodobností
#
# Pro dva nezávislé binomické výběry testujeme například $H_0:p_1-p_2=0$. Jednotky musí být
# nezávislé uvnitř i mezi skupinami. `prop.test()` používá asymptotickou aproximaci, proto
# kontrolujeme očekávané počty úspěchů a neúspěchů; při malých četnostech volíme exaktní postup.
# Podmínka nezávislosti se z tabulky četností ověřit nedá.

# vyrobíme si vhodná data
pi1 <- 0.4
pi2 <- 0.3

dp1 <- runif(n = 100, min = 0, max = 1) < pi1
dp2 <- runif(n = 130, min = 0, max = 1) < pi2

x1 <- sum(dp1)
n1 <- length(dp1)

x2 <- sum(dp2)
n2 <- length(dp2)

x1
n1
x2
n2

# H0: pi1 - pi2 = 0
# HA: pi1 - pi2 != 0

prop.test(
  x = c(x1, x2), n = c(n1, n2), alternative = "two.sided",
  conf.level = 0.95
)

# H0: pi1 - pi2 = 0
# HA: pi1 - pi2 > 0

prop.test(
  x = c(x1, x2), n = c(n1, n2), alternative = "greater",
  conf.level = 0.95
)

# H0: pi1 - pi2 = 0
# HA: pi1 - pi2 < 0

prop.test(
  x = c(x1, x2), n = c(n1, n2), alternative = "less",
  conf.level = 0.95
)

# ## Párový t-test
#
# U dvojího měření téže jednotky nejprve vytvoříme rozdíly $D_i=X_i-Y_i$. Testujeme jejich populační
# průměr $\mu_D$ statistikou
# $$
# t=\frac{\bar D-d_0}{S_D/\sqrt n}.
# $$
# Předpokládáme nezávislost jednotlivých párů a pro přesný malovýběrový test přibližnou normalitu
# rozdílů; normalitu původních sloupců samostatně nepotřebujeme. V R použijeme `t.test(x, y, paired
# = TRUE, mu = d0, alternative = ...)`. Pořadí `x` a `y` určuje znaménko rozdílu i směr jednostranné
# alternativy. Výstup obsahuje test i interval pro střední párový rozdíl.

# ## Intervaly a srovnání podílů
#
# V jedné skupině odhadujeme pravděpodobnost úspěchu podílem $\hat p=x/n$. `binom.test(x, n,
# conf.level = ...)` vrací přesný Clopperův–Pearsonův interval, vhodný i pro malé četnosti. Pro dva
# nezávislé binomické výběry odhadujeme rozdíl $p_1-p_2$; `prop.test(x = c(x1, x2), n = c(n1, n2))`
# vrací odhady v tomto pořadí a interval rozdílu. Jde o chí-kvadrátovou aproximaci, proto
# kontrolujeme očekávané počty úspěchů a neúspěchů. Argument `correct = FALSE` vypíná Yatesovu
# korekci; tuto volbu uvádíme spolu s výsledkem.

# ---

# ### Jiný zápis Leveneova testu v původních podkladech
#
# Původní zápis `car::leveneTest()` používá vzorec hodnoty podle skupiny; například argument `center
# = median` volí centrování mediánem. V tomto notebooku používáme `rstatix::levene_test()` s
# výchozím centrováním mediánem. Jde o stejný typ diagnostiky shody rozptylů v jiném rozhraní,
# nikoli o novou statistickou otázku. Při srovnání výstupů musí být stejné skupiny, zpracování
# chybějících hodnot a volba centra. Nezamítnutí testu samo o sobě neopravňuje předpokládat shodné
# rozptyly.

# ## Nové funkce R v tomto cvičení
#
# Přehled uvádí funkce použité nebo definované v tomto notebooku, které se neobjevily v žádném
# předchozím cvičení. Více notebooků téhož týdne porovnáváme se stejnými předchozími týdny; lokální
# pomocné funkce uvádíme při jejich nové definici.
#
# U společného řádku jsou uvedeny argumenty používané alespoň u jedné z funkcí. Znak `…` označuje
# předávané hodnoty, sloupce či výrazy. Při zápisu s `%>%` se datová tabulka předává jako první
# argument automaticky. Nejde o úplný seznam všech možností funkcí.
#
# | Funkce | Používané parametry | K čemu ji použijeme |
# | --- | --- | --- |
# | `as.factor()` | `x` | Převedeme kategorii na faktor pro četnosti, seskupení a statistické
# modely. |
# | `prop.test()` | `x`, `n`, `alternative` (směr alternativy), `conf.level` (spolehlivost
# intervalu), `correct` | Porovnáme pravděpodobnosti dvou skupin a odhadneme jejich rozdíl pomocí
# aproximace. |
# | `var.test()` | `x`, `y`, `ratio`, `alternative` (směr alternativy), `conf.level` (spolehlivost
# intervalu) | F-testem porovnáme dva rozptyly za předpokladu nezávislých normálních výběrů. |
# | `rstatix::levene_test()` | `data`, `formula` (vztah hodnoty ~ skupina) | Posoudíme shodu
# rozptylů s výchozím centrováním mediánem; diagnostika sama neurčuje volbu testu. |
# | `split()` | `x`, `f` | Rozdělíme vektor nebo tabulku na seznam samostatných skupin. |
# | `unname()` | `obj` | Odstraníme názvy z výsledku při sestavování přehledné výstupní tabulky. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv10).
#
# ### Úloha 1 — Doba hraní ve dvou skupinách
#
# V listu `hraci` vypočtěte nárůst 2019 minus 2018.
#
# - **a)** Pro Linux a Windows určete 90% dolní interval pro střední nárůst;
#
# - **b)** intervalem i testem posuďte kladný nárůst;
#
# - **c)** určete 90% oboustranný interval rozdílu Linux minus Windows;
#
# - **d)** otestujte jeho nenulovost;
#
# - **e)** otestujte, zda je nárůst Windows větší;
#
# - **f)** pro oba systémy odhadněte pravděpodobnost nárůstu nad 10 hodin a 90% interval;
#
# - **g)** otestujte rozdíl těchto pravděpodobností. Průměrné nárůsty jsou 23,6 a 36,7 hodiny;
# oboustranně se neliší ($p\doteq0{,}194$), jednostranné srovnání Windows > Linux je na hranici 10%
# hladiny ($p\doteq0{,}097$).

# Příprava k úloze 1: načteme hráče, vypočteme nárůst a vytvoříme dva nezávislé výběry.
# Stejné skupiny Linux a Windows použijeme ve všech dílčích otázkách.
hraci <- readxl::read_excel("data/data_dvouvyberove.xlsx", sheet = "hraci") %>%
  mutate(narust = odehrane_hod_2019 - odehrane_hod_2018) %>%
  filter(system %in% c("Linux", "WIN"))
narust_linux <- filter(hraci, system == "Linux")$narust
narust_windows <- filter(hraci, system == "WIN")$narust

# Úloha 1a: pro Linux a Windows určíme 90% dolní interval středního nárůstu.
# Pro každou skupinu použijeme jednovýběrový t-interval s alternativou kladného nárůstu.
bind_rows(lapply(split(hraci$narust, hraci$system), function(hodnoty) {
  interval <- t.test(hodnoty, alternative = "greater", conf.level = 0.90)$conf.int
  data.frame(prumer = mean(hodnoty), dolni = interval[1], horni = interval[2])
}), .id = "system")

# Úloha 1b: intervalem i testem posoudíme kladný střední nárůst v každém systému.
# Z t-testů vypíšeme odhad, dolní mez a p-hodnotu pro H0: mu = 0 proti HA: mu > 0.
bind_rows(lapply(split(hraci$narust, hraci$system), function(hodnoty) {
  test <- t.test(hodnoty, mu = 0, alternative = "greater", conf.level = 0.90)
  data.frame(prumer = unname(test$estimate), dolni = test$conf.int[1],
    statistika = unname(test$statistic), p_hodnota = test$p.value)
}), .id = "system")

# Úloha 1c: určíme 90% oboustranný interval rozdílu průměrných nárůstů Linux minus Windows.
# Welchův interval nevyžaduje shodné rozptyly obou nezávislých skupin.
test_linux_windows <- t.test(narust_linux, narust_windows,
  alternative = "two.sided", conf.level = 0.90)
c(odhad_linux_minus_windows = mean(narust_linux) - mean(narust_windows),
  dolni = test_linux_windows$conf.int[1], horni = test_linux_windows$conf.int[2])

# Úloha 1d: otestujeme H0 o nulovém rozdílu průměrných nárůstů proti oboustranné alternativě.
# Použijeme stejný Welchův model jako u intervalu a oddělíme jeho testový výstup.
test_linux_windows[c("statistic", "parameter", "p.value", "estimate")]

# Úloha 1e: otestujeme, zda je střední nárůst Windows větší než střední nárůst Linuxu.
# Pořadí argumentů Windows minus Linux zajistí správný směr alternativy „greater“.
t.test(narust_windows, narust_linux, alternative = "greater", conf.level = 0.90)

# Úloha 1f: odhadneme pravděpodobnost nárůstu nad 10 hodin a přesný 90% interval pro oba systémy.
# Úspěchy počítáme v každé skupině zvlášť a použijeme Clopperův–Pearsonův interval.
uspechy <- hraci %>% group_by(system) %>%
  summarise(x = sum(narust > 10), n = n(), .groups = "drop")
bind_rows(lapply(seq_len(nrow(uspechy)), function(i) {
  test <- binom.test(uspechy$x[i], uspechy$n[i], conf.level = 0.90)
  data.frame(system = uspechy$system[i], x = uspechy$x[i], n = uspechy$n[i],
    podil = uspechy$x[i] / uspechy$n[i], dolni = test$conf.int[1], horni = test$conf.int[2])
}))

# Úloha 1g: otestujeme shodu pravděpodobností nárůstu nad 10 hodin mezi systémy.
# Dvouvýběrový test podílů používá stejné úspěchy a rozsahy jako předchozí intervaly.
prop.test(uspechy$x, uspechy$n, correct = FALSE, conf.level = 0.90)

# ### Úloha 2 — Výsledek rehabilitace
#
# V listu `pacienti`:
#
# - **a)** ověřte jednostranným testem a intervalem, zda měla skupina A před rehabilitací horší stav
# než B;
#
# - **b)** pro všech 60 spárovaných měření ověřte, zda skóre po rehabilitaci vzrostlo. Skupina A má
# průkazně nižší počáteční skóre ($p<10^{-5}$); průměrný párový nárůst je 10,75 bodu a je průkazně
# kladný ($p<10^{-7}$).

# Příprava k úloze 2: načteme pacienty a oddělíme počáteční skóre nezávislých skupin A a B.
# Párovou část ponecháme v pořadí řádků, protože před a po patří stejnému pacientovi.
pacienti <- readxl::read_excel("data/data_dvouvyberove.xlsx", sheet = "pacienti")
skore_a <- filter(pacienti, skupina == "A")$pred_rehab
skore_b <- filter(pacienti, skupina == "B")$pred_rehab

# Úloha 2a: testem a intervalem ověříme, zda skupina A měla před rehabilitací nižší skóre než B.
# Jde o dva nezávislé výběry; Welchův t-test použijeme s alternativou A minus B < 0.
t.test(skore_a, skore_b, alternative = "less", conf.level = 0.95)

# Úloha 2b: u všech 60 párů ověříme, zda skóre po rehabilitaci vzrostlo.
# Párový t-test pracuje s rozdíly po minus před a testuje jejich kladný průměr.
t.test(pacienti$po_rehab, pacienti$pred_rehab, paired = TRUE,
  alternative = "greater", conf.level = 0.95)

# ## Původní ze sbírky
# ### Příklad 1.
# Data v souboru `data/testy_dvouvyberove.xlsx` v listu `cholesterol2` udávají hladinu cholesterolu
# v krvi mužů dvou různých věkových skupin (20-30 letých a 40-50 letých). Ověřte na hladině
# významnosti 0,05 hypotézu, zda se hladina cholesterolu v krvi starších mužů neliší od hladiny
# cholesterolu v krvi mladších mužů.

# Načtení dat
chol <- readxl::read_excel("data/testy_dvouvyberove.xlsx",
  sheet = "cholesterol2",
  skip = 1
)
colnames(chol) <- c("mladsi", "starsi")
head(chol)

# Převod do standardního datového formátu
chol_s <- stack(chol)
chol_s <- na.omit(chol_s)
colnames(chol_s) <- c("hodnoty", "skupina")
head(chol_s)

# Explorační analýza - zhodnocení OP
boxplot(chol_s$hodnoty ~ chol_s$skupina)

# Boxplot označuje kandidáty k věcnému prověření, není pravidlem pro mazání dat.
# Bez doložené chyby měření ponecháváme všechna pozorování v analýze.
chol_s$hodnoty_bez <- chol_s$hodnoty
boxplot(hodnoty_bez ~ skupina, data = chol_s)

library(dplyr)

chol_s %>%
  group_by(skupina) %>%
  summarise(
    pocet = sum(!is.na(hodnoty_bez)),
    prumer = mean(hodnoty_bez, na.rm = TRUE),
    smer_odch = sd(hodnoty_bez, na.rm = TRUE)
  )

# zaokrouhlování -> 3 platné cifry -> dle sd na tisíciny

# **Cílový parametr a test zvolíme podle otázky, návrhu a předpokladů metody.**

# Ověření normality
chol_s %>%
  group_by(skupina) %>%
  summarise(norm_pval = shapiro.test(hodnoty_bez)$p.value)

# normalita na hl. významnosti 0.05 OK

# Ověření shody rozptylů

# Exploračně
rozptyly <- chol_s %>%
  group_by(skupina) %>%
  summarise(rozptyl = sd(hodnoty_bez, na.rm = TRUE)^2)
rozptyly
max(rozptyly$rozptyl) / min(rozptyly$rozptyl)

# explorační posouzení: poměr nejvetšího ku nejmenšímu je > než 2
# -> nepředpokládám shodu rozptylu

# Exaktně pomocí F-testu

# H0: sigma_starsi = sigma_mladsi
# Ha: sigma_starsi <> sigma_mladsi

# vyberu si žádaná data
starsi_bez <- chol_s$hodnoty_bez[chol_s$skupina == "starsi"]
mladsi_bez <- chol_s$hodnoty_bez[chol_s$skupina == "mladsi"]

var.test(x = starsi_bez, y = mladsi_bez, ratio = 1, conf.level = 0.95)

# Na hl. významnosti 0.05 zamítáme předpoklad o shodě rozptylů
# Pozorovanou neshodu mezi rozptyly lze na hladině významnosti 0,05
# označit za statisticky významnou.

# Ověření shody středních hodnot (Aspinové-Welchův test)

# H0: mu_starsi - mu_mladsi = 0
# Ha: mu_starsi - mu_mladsi != 0

t.test(
  x = starsi_bez, y = mladsi_bez, mu = 0,
  alternative = "two.sided", var.equal = FALSE, conf.level = 0.95
)

# na hl. významnosti 0.05 zamítáme H0-> existuje stat. významný rozdíl.

# H0: mu_starsi = mu_mladsi (mu_starsi - mu_mladsi = 0)
# Ha: mu_starsi > mu_mladsi (mu_starsi - mu_mladsi > 0)

t.test(
  x = starsi_bez, y = mladsi_bez, mu = 0, alternative = "greater",
  var.equal = FALSE, conf.level = 0.95
)

# Na hladině významnosti 0,05 zamítáme předpoklad o shodě středních
# hodnot cholesterolu ve skupinách mladších a starších mužů ve prospěch
# alternativy, že starší muži mají vyšší střední hladinu cholesterolu
# než muži mladší
# Dle výsledků výběrového šetření očekáváme, že střední obsah
# cholesterolu v krvi straších mužů bude cca o 0,524 mmol/l vyšší než
# střední obsah chol. u mladších mužů. Dle 95% levostranný interv.
# odhadu daného rozdílu očekáváme střední obsah cholesterolu u
# starších mužů minimálně o 0,457 mmol/l větší než stř. hodnota
# cholesterolu u mladších mužů.

# ### Příklad 2.
# Údaje v souboru deprese.xls představují délku remise ve dnech z prostého náhodného výběru ze dvou
# různých skupin pacientů (pacienti s endogenní depresi a pacienti s neurotickou depresí). Ověřte,
# zda je pozorovaný rozdíl mezi průměrnou délkou remise u těchto dvou skupin pacientů statisticky
# významný.

# Načtení dat z xlsx souboru (pomoci balíčku readxl)
deprese <- readxl::read_excel("data/testy_dvouvyberove.xlsx",
  sheet = "deprese"
)
colnames(deprese) <- c("endo", "neuro")

head(deprese)

# Převod do standardního datového formátu
deprese_s <- stack(deprese)
deprese_s <- na.omit(deprese_s)
colnames(deprese_s) <- c("hodnoty", "skupina")

head(deprese_s)

# Explorační analýza
boxplot(deprese_s$hodnoty ~ deprese_s$skupina)

# Data neobsahují odlehlá pozorování.

library(dplyr)

deprese_s %>%
  group_by(skupina) %>%
  summarise(
    pocet = length(hodnoty),
    prumer = mean(hodnoty),
    smer_odch = sd(hodnoty)
  )

# zaokrouhlování -> 3 platné cifry -> dle sd na jednotky

# **Cílový parametr a test zvolíme podle otázky, návrhu a předpokladů metody.**

# Ověření normality
# Předpoklad normality ověříme Shapirovovým - Wilkovovým testem.
deprese_s %>%
  group_by(skupina) %>%
  summarise(norm_pval = shapiro.test(hodnoty)$p.value)


# Na hl. významnosti 0,05 zamítáme předpoklad normality

# alespoň orientačne zkontrolujeme podobnost rozdělení

# vybereme si data pro jednodušší zpracování

neuro <- deprese_s$hodnoty[deprese_s$skupina == "neuro"]
endo <- deprese_s$hodnoty[deprese_s$skupina == "endo"]


par(mfrow = c(1, 2))
hist(neuro)
hist(endo)

# Příklad 2: primárně testujeme H0: mu_neuro - mu_endo = 0 proti oboustranné alternativě.
# Welchův t-test cílí na rozdíl průměrů; při těchto šikmých datech jej chápeme jako velkovýběrovou aproximaci.
test_prumeru_remise <- t.test(
  x = neuro, y = endo, mu = 0, alternative = "two.sided",
  var.equal = FALSE, conf.level = 0.95
)
test_prumeru_remise

# Volitelná odlišná otázka: porovnáme rozdělení remise Mannovým–Whitneyovým testem.
# Při posunovém modelu interval odhaduje Hodgesův–Lehmannův posun; obecně nejde o rozdíl průměrů ani mediánů.
wilcox.test(
  x = neuro, y = endo, mu = 0, alternative = "two.sided",
  conf.level = 0.95, conf.int = TRUE
)

# ### Příklad 3.
# Sledujeme osmolalitu moči na lůžkové stanici v 08:00 hodin a v 11:00 hodin u 16 mužů. Na základě
# výsledků uvedených v souboru osmolalita.xls ověřte, zda se osmolalita statisticky významně
# zvýšila.

# Načtení dat
osmolalita <- readxl::read_excel("data/testy_dvouvyberove.xlsx",
  sheet = "osmolalita", skip = 1
)
osmolalita <- osmolalita[, c(2, 3)]
colnames(osmolalita) <- c("o8", "o11")
head(osmolalita)

# Výpočet nárůstu osmolality
osmolalita$narust <- osmolalita$o11 - osmolalita$o8

# Explorační analýza
par(mfrow = c(1, 1))
boxplot(osmolalita$narust)

# Data obsahují odlehlá pozorování.

# U párového testu kontrolujeme rozdělení párových rozdílů.
# Bez doložené chyby měření pozorování automaticky nevyřazujeme.
osmolalita$narust_bez <- osmolalita$narust
boxplot(osmolalita$narust_bez)

# Explorační analýza pro data bez odlehlých pozorování
library(dplyr)

osmolalita %>% summarise(
  pocet = sum(!is.na(narust_bez)),
  prumer = mean(narust_bez, na.rm = TRUE),
  smer_odch = sd(narust_bez, na.rm = TRUE)
)

# zaokrouhlování -> 2 platné cifry -> dle sd na jednotky

# Ověření normality
# Předpoklad normality ověříme Shapirovým - Wilkovým testem.
shapiro.test(osmolalita$narust_bez)
# Na hl. významnosti 0.05 nelze předpoklad normality zamítnout
# (Shapirův-Wilkův test, W = 0,949, p-hodnota viz výstup).

# Párový t-test
# H0: mu_narust = 0 mm
# Ha: mu_narust > 0 mm

t.test(osmolalita$narust_bez, mu = 0, alternative = "greater")

# Dle výběrového šetření lze očekávat, že osmolalita moči se
# mezi 8 a 11 hodinou zvýší o cca 24 mmol/kg. Dle 95% intervalového odhadu
# lze očekávat, že dojde k navýšení osmolality minimálně o 10 mmol/kg).
# Na hladině významnosti 0,05 lze tento nárůst označit za statisticky
# významný (párový t-test, t = 3,1, df = 13, p-hodnota viz výstup).

# ### Příklad 4.
# Byly testovány polovodičové součástky dvou výrobců - MM a PP. MM prohlašuje, že její výrobky mají
# nižší procento vadných kusů. Pro ověření tohoto tvrzení bylo z produkce MM náhodně vybráno 200
# součástek, z nichž 14 bylo vadných. Podobný experiment byl proveden u firmy PP s výsledkem 10
# vadných ze 100 náhodně vybraných součástek.
# ### a)
# Otestujte tvrzení firmy MM čistým testem významnosti.

# Příprava k příkladu 4: zapíšeme počty vadných součástek a rozsahy výběrů obou výrobců.
# Podíly a očekávané četnosti připravíme společně pro test i interval rozdílu.
x_mm <- 14
n_mm <- 200
x_pp <- 10
n_pp <- 100
data.frame(vyrobce = c("MM", "PP"), vadne = c(x_mm, x_pp), n = c(n_mm, n_pp),
  podil = c(x_mm / n_mm, x_pp / n_pp))

# Příklad 4a: čistým testem ověříme tvrzení, že MM má nižší podíl vadných výrobků než PP.
# Testujeme H0: p_PP = p_MM proti HA: p_PP > p_MM a kontrolujeme očekávané četnosti.
test_pp_mm <- prop.test(x = c(x_pp, x_mm), n = c(n_pp, n_mm),
  alternative = "greater", conf.level = 0.95)
test_pp_mm$expected
test_pp_mm[c("statistic", "parameter", "p.value", "estimate")]

# ### b)
# Otestujte tvrzení firmy MM prostřednictvím intervalového odhadu na hladině významnosti 0,05.

# Příklad 4b: tvrzení MM posoudíme jednostranným 95% intervalem rozdílu p_PP minus p_MM.
# Kladná dolní mez ve směru alternativy by podpořila nižší vadnost MM.
test_pp_mm$estimate
test_pp_mm$conf.int
