# Generováno z CV9/testovani_hypotez.ipynb. Upravujte zdrojový notebook.


# # Cvičení 9 — Jednovýběrové testy hypotéz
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

# ## 1. Od intervalů spolehlivosti k testům hypotéz
#
# Test porovnává data s přesně formulovanou nulovou hypotézou $H_0$ a alternativou $H_A$. Při
# $p\leq\alpha$ zamítáme $H_0$; jinak ji nezamítáme. Nezamítnutí není důkaz její pravdivosti.
# Hladina $\alpha$ omezuje pravděpodobnost chyby I. druhu při platné $H_0$. Chyba II. druhu a síla
# závisejí na skutečné alternativě, velikosti efektu, variabilitě a rozsahu výběru; nejsou pevně
# rovny jedné hodnotě bez těchto údajů.

# ## II. Intervalový odhad a hladina významnosti -> Klasický test

# mějme data z normálního rozdělení
data <- readxl::read_excel("data/uvod.xlsx")
head(data)

shapiro.test(data$data) # test normality

# Vyrobíme 95% intervalový odhad střední hodnoty pomocí t-testu:

t.test(data$data, alternative = "two.sided", conf.level = 0.95)$conf.int

# Představme si nyní, že chceme testovat hypotézu:<br>
# $H_0$: $\mu = 100$<br>
# $H_A$: $\mu \neq 100$<br>
# Jaké by bylo rozhodnutí vzhledem k spočtenému IO a tedy hladině významnosti $\alpha = 0.05$?

# Představme si dále, že chceme testovat hypotézu:<br>
# $H_0$: $\mu = 105$<br>
# $H_A$: $\mu \neq 105$<br>
# Jaké by bylo rozhodnutí vzhledem k spočtenému IO a tedy hladině významnosti $\alpha = 0.05$?

# **To co jsme právě udělali se nazývá klasický test.**<br>
# Ukážeme si ještě klasické testy pro jednostranné alternativy.<br>
# $H_0$: $\mu = 105$<br>
# $H_A$: $\mu > 105$<br>

t.test(data$data, alternative = "greater", conf.level = 0.95)$conf.int

# $H_0$: $\mu = 105$<br>
# $H_A$: $\mu < 105$<br>

t.test(data$data, alternative = "less", conf.level = 0.95)$conf.int

# Jednostrannou alternativu určujeme před pohledem na data podle věcné otázky. Nulová a alternativní
# hypotéza nejsou „více či méně pravděpodobné“ výsledky; klasický frekventistický test jim
# pravděpodobnosti nepřiřazuje.
#
# ## Čistý test významnosti a souvislost s intervalem
#
# U oboustranného testu na hladině $\alpha$ zamítáme právě ty nulové hodnoty, které neleží v
# odpovídajícím $100(1-\alpha)$% intervalu spolehlivosti. U jednostranných testů musí souhlasit směr
# alternativy a jednostranného intervalu.

# H_0: mu = 105
# H_A: mu <> 105
t.test(data$data, mu = 105, alternative = "two.sided")

t.test(data$data, mu = 105, alternative = "two.sided")$p.value

# P-hodnota je za platnosti $H_0$ pravděpodobnost výsledku alespoň tak extrémního ve směru
# alternativy, jako byl pozorován. Je to nejmenší hladina významnosti, při které bychom danou $H_0$
# zamítli. Není to pravděpodobnost, že $H_0$ platí, ani míra velikosti účinku.

# H_0: mu = 105
# H_A: mu <> 105

p_hod <- t.test(data$data, mu = 105, alternative = "two.sided")$p.value
p_hod

t.test(data$data, alternative = "two.sided", conf.level = 1 - p_hod)$conf.int

# H_0: mu = 105
# H_A: mu > 105

p_hod <- t.test(data$data, mu = 105, alternative = "greater")$p.value
p_hod

t.test(data$data, alternative = "greater", conf.level = 1 - p_hod)$conf.int

# H_0: mu = 105
# H_A: mu < 105

p_hod <- t.test(data$data, mu = 105, alternative = "less")$p.value
p_hod

t.test(data$data, alternative = "less", conf.level = 1 - p_hod)$conf.int

# ---

# ## 2. Jednovýběrové testy polohy
#
# ### T-test střední hodnoty
#
# Jednovýběrový t-test testuje populační průměr. Předpokládá nezávislý výběr; přesný je při
# normalitě a u větších výběrů bývá odolný vůči mírným odchylkám. Výrazná šikmost a odlehlé hodnoty
# mohou být problém. Q–Q graf a věcný kontext jsou užitečnější než automatická volba testu podle
# Shapirovy–Wilkovy p-hodnoty.

# H_0: mu = 100
# H_A: mu <> 100
t.test(data$data, mu = 100, alternative = "two.sided")$p.value

# H_0: mu = 100
# H_A: mu > 100
t.test(data$data, mu = 100, alternative = "greater")$p.value

# H_0: mu = 100
# H_A: mu < 100
t.test(data$data, mu = 100, alternative = "less")$p.value

# ### Wilcoxonův pořadový test
#
# Jednovýběrový Wilcoxonův test pracuje s pořadími absolutních odchylek. Obecně testuje
# pseudomedián; jako test mediánu či posunu jej interpretujeme při spojitém a symetrickém rozdělení.
# Vyžaduje nezávislá pozorování. Nezamítnutý test symetrie symetrii nedokazuje.

# H_0: X_0.5 = 100
# H_A: X_0.5 <> 100
wilcox.test(data$data, mu = 100, alternative = "two.sided")$p.value

# H_0: X_0.5 = 100
# H_A: X_0.5 > 100
wilcox.test(data$data, mu = 100, alternative = "greater")$p.value

# H_0: X_0.5 = 100
# H_A: X_0.5 < 100
wilcox.test(data$data, mu = 100, alternative = "less")$p.value

# ### Znaménkový test mediánu
#
# Znaménkový test porovnává počty pozorování nad a pod hypotetickým mediánem. Vyžaduje nezávislost;
# při spojitém rozdělení má jednoduché přesné binomické rozdělení. Je použitelný i pro malé výběry,
# ale při shodách s hypotetickou hodnotou je nutné uvést jejich zpracování.

# H_0: X_0.5 = 100
# H_A: X_0.5 <> 100
BSDA::SIGN.test(data$data, md = 100, alternative = "two.sided")$p.value

# H_0: X_0.5 = 100
# H_A: X_0.5 > 100
BSDA::SIGN.test(data$data, md = 100, alternative = "greater")$p.value

# H_0: X_0.5 = 100
# H_A: X_0.5 < 100
BSDA::SIGN.test(data$data, md = 100, alternative = "less")$p.value

# ## 3. Test směrodatné odchylky
#
# Chí-kvadrát test populačního rozptylu, a ekvivalentně směrodatné odchylky, je přesný pro nezávislý
# výběr z normálního rozdělení. Je citlivý na nenormalitu a odlehlé hodnoty. Předpoklad neposuzujeme
# pouze podle jednoho testu normality.

# H_0: sigma = 10
# H_A: sigma <> 10
EnvStats::varTest(data$data,
  sigma.squared = 10 * 10,
  alternative = "two.sided"
)$p.value

# H_0: sigma = 10
# H_A: sigma > 10
EnvStats::varTest(data$data,
  sigma.squared = 10 * 10,
  alternative = "greater"
)$p.value

# H_0: sigma = 10
# H_A: sigma < 10
EnvStats::varTest(data$data,
  sigma.squared = 10 * 10,
  alternative = "less"
)$p.value

# ## 4. Test jedné pravděpodobnosti
#
# Při nezávislých Bernoulliho pokusech testujeme parametr $p$ z počtu úspěchů $x$ a rozsahu $n$.
# `binom.test()` je přesný a nepotřebuje velkovýběrovou podmínku. `prop.test()` je aproximace; před
# použitím kontrolujeme očekávané počty úspěchů a neúspěchů.

pi <- 0.3
data_bin <- runif(n = 100, min = 0, max = 1) < pi

n <- length(data_bin)
x <- sum(data_bin)
n
x

# H_0: pi = 0.2
# H_A: pi <> 0.2
binom.test(x = x, n = n, p = 0.2, alternative = "two.sided")$p.value

# H_0: pi = 0.2
# H_A: pi > 0.2
binom.test(x = x, n = n, p = 0.2, alternative = "greater")$p.value

# H_0: pi = 0.2
# H_A: pi < 0.2
binom.test(x = x, n = n, p = 0.2, alternative = "less")$p.value

# ---

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv9).
#
# ### Úloha 1 — Tvrzení o průměrném IQ
#
# Ve výběru $n=20$ studentů je $\bar x=110$ a $s=10$. Na hladině $\alpha=0{,}05$:
#
# - **a)** oboustranným intervalem posuďte rozdíl od 108;
#
# - **b)** totéž čistým oboustranným testem;
#
# - **c)** jednostranným intervalem posuďte, zda průměr převyšuje 108;
#
# - **d)** totéž čistým jednostranným testem.
#
# Předpokládáme nezávislý náhodný výběr a normalitu základního rozdělení. Z agregovaných údajů
# normalitu ověřit nelze. Pro oboustranný test vychází $p\doteq0{,}382$, pro alternativu $\mu>108$
# pak $p\doteq0{,}191$; na 5% hladině $H_0$ nezamítáme.

t_agreg <- function(mu0, alternativa) {
  n <- 20
  xbar <- 110
  s <- 10
  t <- (xbar - mu0) / (s / sqrt(n))
  p <- switch(alternativa,
    two.sided = 2 * pt(-abs(t), n - 1),
    greater = pt(t, n - 1, lower.tail = FALSE),
    less = pt(t, n - 1)
  )
  data.frame(mu0, alternativa, t, df = n - 1, p_hodnota = p)
}
bind_rows(t_agreg(108, "two.sided"), t_agreg(108, "greater"))
# Stejné rozhodnutí z odpovídajících intervalů pro průměr.
prumer_iq <- 110
chyba_prumeru <- 10 / sqrt(20)
interval_iq <- prumer_iq + c(-1, 1) * qt(0.975, 19) * chyba_prumeru
dolni_mez_iq <- prumer_iq - qt(0.95, 19) * chyba_prumeru
interval_iq
c(dolni_mez_iq, Inf)
c(rozdil_od_108 = 108 < interval_iq[1] || 108 > interval_iq[2],
  prumer_nad_108 = dolni_mez_iq > 108)

# ### Úloha 2 — Doba hraní uživatelů Linuxu
#
# V `data_hraci2.xlsx` vyberte hráče s Linuxem. Na hladině 0,10:
#
# - **a)** intervalem ověřte, zda střední doba v roce 2018 převyšuje 300 hodin;
#
# - **b)** totéž čistým testem;
#
# - **c)** intervalem i testem ověřte, zda je směrodatná odchylka nižší než 25 hodin;
#
# - **d)** intervalem i testem ověřte, zda podíl hráčů nad 280 hodin převyšuje 60 %. Výsledné
# p-hodnoty jsou přibližně 0,863; 0,266; 0,034. Důkaz na 10% hladině podporuje jen poslední tvrzení.

hraci <- readxl::read_excel("data/data_hraci2.xlsx", sheet = "hraci")
x <- hraci %>%
  filter(system == "Linux") %>%
  pull(odehrane_hod_2018)
alpha <- 0.10
t.test(x, mu = 300, alternative = "greater", conf.level = .90)
n <- length(x)
s2 <- var(x)
stat <- (n - 1) * s2 / 25^2
data.frame(
  sd = sd(x),
  horni_mez = sqrt((n - 1) * s2 / qchisq(
    alpha,
    n - 1
  )),
  statistika = stat,
  p_hodnota = pchisq(
    stat,
    n - 1
  )
)
binom.test(sum(x > 280), n, p = .60, alternative = "greater", conf.level = .90)

# ## Původní ze sbírky
# ### Příklad 1.
# Máme výběr 216 pacientů a změřili jsme jejich bílkovinné sérum (soubor
# `data/testy_jednovyberove.xlsx` list `bilk_serum`). Ověřte, zda se průměrné bílkovinné sérum
# (Albumin) všech pacientů tohoto typu (populační průměr µ) statisticky významně liší od hodnoty 35
# g/l.

# Načtení dat z xlsx souboru (pomoci balíčku readxl)
albumin <- readxl::read_excel("data/testy_jednovyberove.xlsx",
  sheet = "bilk_serum"
)
colnames(albumin) <- "hodnoty"
head(albumin)

# Explorační analýza - zhodnocení OP
boxplot(albumin$hodnoty)

# Předpoklad normality ověříme Shapirovovým - Wilkovovým testem.
# H0: Data jsou výběrem z normálního rozdělení.
# Ha: Data nejsou výběrem z normálního rozdělení.
shapiro.test(albumin$hodnoty)
# p-value > 0.05 -> Na hl. významnosti 0,05 nelze předpoklad normality zamít.

# T-test volíme pro otázku o průměru a s ohledem na návrh a tvar dat.
# H0: mu = 35 g/l; HA: mu != 35 g/l
t.test(albumin$hodnoty, mu = 35, alternative = "two.sided")
# Rozhodnutí vychází z p-hodnoty ve výstupu; uvádíme i velikost odchylky a interval.

# Pokud budeme chtít zaokrouhlovat:
length(albumin$hodnoty) # sd zaokrouhlujeme na 3 platné cifry
sd(albumin$hodnoty) # sd a míry polohy zaokrouhlujeme na tisíciny

# ### Příklad 2.
# V souboru `data/testy_jednovyberove.xlsx` list `preziti` jsou uvedeny doby přežití pro 100
# pacientů s rakovinou plic léčených novým lékem. Z předchozích studií je známo, že průměrné přežití
# takových pacientů bez podávání nového léku je 22,2 měsíce. Lze na základě těchto dat usoudit, že
# nový lék prodlužuje přežití?

# Načtení dat z xlsx souboru (pomoci balíčku readxl)
preziti <- readxl::read_excel("data/testy_jednovyberove.xlsx",
  sheet = "preziti"
)
colnames(preziti) <- "hodnoty"
head(preziti)

## Explorační analýza - zhodnocení OP -> zhodnocení typu rozdělení
par(mfrow = c(1, 2)) # matice grafů 1x2

boxplot(preziti$hodnoty)
hist(preziti$hodnoty)

# **Odlehlá pozorování neodstraňujeme automaticky.** Nejdříve ověříme chybu měření či zadání a
# posoudíme mechanismus vzniku dat. U přirozeně pravostranně zešikmeného rozdělení mohou být vysoké
# hodnoty legitimní; případné vyřazení musí mít předem obhajitelné pravidlo a analýza má uvést
# citlivost závěru.

# Cílovým parametrem je medián, proto použijeme znaménkový test.
# H0: median = 22,2 měsíce; HA: median > 22,2 měsíce
BSDA::SIGN.test(preziti$hodnoty, md = 22.2, alternative = "greater", conf.level = .95)
# Nezamítnutí H0 není důkaz rovnosti mediánu.

# lepší závěr je, že medián doby přežití se statisticky významně neliší od 22,2 měsíců

# H0: median = 22,2 měsíců
# Ha: median != 22,2 měsíců

BSDA::SIGN.test(preziti$hodnoty,
  md = 22.2,
  alternative = "two.sided", conf.level = 0.95
)

# pokud chceme výsledek zaokrouhlit
length(preziti$hodnoty)
sd(preziti$hodnoty)

# ### Příklad 3.
# Automat vyrábí pístové kroužky o daném průměru. Výrobce udává, že směrodatná odchylka průměru
# kroužku je 0,05 mm. K ověření této informace bylo náhodně vybráno 80 kroužků a vypočtena
# směrodatná odchylka jejich průměru 0,04 mm. Lze tento rozdíl považovat za statisticky významný ve
# smyslu zlepšení kvality produkce? Ověřte čistým testem významnosti. Předpokládejte, že průměr
# pístových kroužků má normální rozdělení.

# Test o směrodatné odchylce

# Předpokládáme normalitu dat (dle zadání)
n <- 80 # rozsah souboru
s <- 0.04 # mm .... výběrová směrodatná odchylka (bodový odhad sm. odchylky)

# H0: sigma = 0.05 mm
# Ha: sigma < 0.05 mm

x_obs <- (n - 1) * s^2 / 0.05^2
x_obs

p_hodnota <- pchisq(x_obs, n - 1)
p_hodnota

# p_hodnota < 0.05 -> Na hladině významnosti 0,05 zamítáme nulovou hypotézu
# ve prospěch alternativní hypotézy
# Směr. odchylka průměru kroužku je statisticky významně menší než 0,05 mm.

# ### Příklad 4.
# Automat vyrábí pístové kroužky o daném průměru. Výrobce udává, že směrodatná odchylka průměru
# kroužku je 0,05 mm. K ověření této informace bylo náhodně vybráno 80 kroužků a byl změřen jejich
# průměr (soubor `data/testy_jednovyberove.xlsx` list `krouzky`). Lze zjištěné výsledky považovat za
# statisticky významné ve smyslu zlepšení kvality produkce? Ověřte čistým testem významnosti.

# Načtení dat z xlsx souboru (pomoci balíčku readxl)
krouzky <- readxl::read_excel("data/testy_jednovyberove.xlsx",
  sheet = "krouzky"
)
colnames(krouzky) <- "hodnoty"
head(krouzky)

# Explorační analýza - zhodnocení OP
boxplot(krouzky$hodnoty)

# Boxplot označuje kandidáty k prověření, nikoli body k automatickému smazání.
krouzky <- krouzky %>% mutate(hodnoty_bez = hodnoty)
boxplot(krouzky$hodnoty_bez)

# test normality.
# Předpoklad normality ověříme Shapirovovým . Wilkovovým testem.
shapiro.test(krouzky$hodnoty_bez)
# p-value > 0.05 -> Na hl. významnosti 0,05 nelze předpoklad norm. zamítnout

# test na míru variability -> test o rozptylu

# H0: sigma = 0,05 mm
# Ha: sigma < 0,05 mm
EnvStats::varTest(krouzky$hodnoty_bez,
  sigma.squared = 0.05^2,
  alternative = "less"
)

# p-value < 0.05 -> Na hladině významnosti 0,05 zamítáme H0 ve prospěch Ha

# Jak najít 95% intervalový odhad směrodatné odchylky?
pom <- EnvStats::varTest(krouzky$hodnoty_bez,
  sigma.squared = 0.05^2,
  alternative = "less", conf.level = 0.95
)

sqrt(pom$conf.int)

# jak budeme zaokrouhlovat?
length(na.omit(krouzky$hodnoty_bez)) # sd zaokrouhlujeme na 3 platné cifry
sd(krouzky$hodnoty_bez, na.rm = TRUE) # sd a míry polohy zaokr. na tisíciny

# ### Příklad 5.
# Firma TT udává, že 1 % jejich rezistorů nesplňuje požadovaná kritéria. V testované dodávce 1000 ks
# bylo nalezeno 15 nevyhovujících rezistorů. Potvrzuje tento výsledek tvrzení TT? Ověřte čistým
# testem významnosti.

n <- 1000 # rozsah výběru
x <- 15 # počet "úspěchů"
p <- x / n # relativní četnost (bodový odhad pravděpodobnosti)
p

# Ověření předpokladů
9 / (p * (1 - p))
# Dále předpokládáme  n/N < 0.05, tj. že daná populace (rezistorů) má rozsah
# alespoň 1000/0.05 = 1000*20 = 20 000 rezistorů

## Clopperův - Pearsonův (exaktní) test
## H0: pi = 0.01
## Ha: pi != 0.01

binom.test(x = x, n = n, p = 0.01, alternative = "two.sided")
