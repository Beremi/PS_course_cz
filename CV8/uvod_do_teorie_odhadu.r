# Generováno z CV8/uvod_do_teorie_odhadu.ipynb. Upravujte zdrojový notebook.


# # Cvičení 8 — Bodové a intervalové odhady
#
# Michal Béreš, Martina Litschmannová, Veronika Kubíčková
#
# ---

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

set.seed(123)
suppressPackageStartupMessages(library(dplyr))
alpha <- 0.05

# ## 1. Co je interval spolehlivosti?
#
# Z náhodného výběru odhadujeme neznámý parametr základního rozdělení. Interval spolehlivosti je
# náhodný interval vypočtený z dat; při opakování stejného výběrového postupu pokryje skutečný
# parametr v podílu $1-\alpha$ případů. Po pozorování dat jsou jeho meze pevné, proto 95%
# spolehlivost neznamená 95% pravděpodobnost parametru uvnitř konkrétního intervalu.

n <- 30 # velikost výběru
mu <- 100 # střední hodnota
sigma <- 10 # směr. odchylka

# simulace náhodného výběru ze zadané náhodné veličiny
vyber <- rnorm(n = n, mean = mu, sd = sigma)

X <- mean(vyber) # výběrový průměr jako bodový odhad
S <- sd(vyber) # výběrová směr. odch.
X
S

# Pro přehlednost si můžeme výběr vizualizovat.

options(repr.plot.width = 12) # šířka grafů v Jupyteru
par(mfrow = c(1, 2)) # matice grafů 1x2

hist(vyber)
boxplot(vyber)

# ### Odvození intervalu pro střední hodnotu
#
# Pro nezávislý výběr $X_1,\ldots,X_n$ z normálního rozdělení s neznámým rozptylem platí pivot
# $$T=\frac{\bar X-\mu}{S/\sqrt n}\sim t_{n-1}.$$
# Volíme kvantily tak, aby střední oblast Studentova rozdělení měla pravděpodobnost $1-\alpha$.
# Hladina $\alpha$ je dlouhodobá pravděpodobnost nepokrytí při opakování postupu.

# Pro oboustranný interval položíme
# $$a=t_{n-1;\alpha/2},\qquad b=t_{n-1;1-\alpha/2},$$
# takže $P(a<T<b)=1-\alpha$. Díky symetrii Studentova rozdělení je $a=-b$.

# maximální pravděpodobnost s jakou připouštíme aby
# skutečná st. hod. ležela mimo sestrojený interval
alpha <- 0.05

# příslušné kvantily studentova rozdělení
t_low <- qt(alpha / 2, df = n - 1)
t_high <- qt(1 - alpha / 2, df = n - 1)

t_low
t_high

# Po dosazení a vyřešení nerovnosti vzhledem k $\mu$ dostaneme
# $$P\left(\bar X-t_{n-1;1-\alpha/2}\frac{S}{\sqrt n}<\mu<\bar X+t_{n-1;1-\alpha/2}\frac{S}{\sqrt
# n}\right)=1-\alpha.$$
# Náhodné jsou meze intervalu; populační parametr $\mu$ je pevný.

I_dolni <- X - t_high * S / sqrt(n)
I_horni <- X - t_low * S / sqrt(n)
paste("P(", I_dolni, " < µ < ", I_horni, ") ≥ ", 1 - alpha)

# Tento konkrétní odhad, můžeme dostat také pomocí Rkovské funkce t.test:

t.test(vyber, alternative = "two.sided", conf.level = 1 - alpha)$conf.int

# #### Otestování intervalového odhadu na více výběrech
#
# - pro normální rozdělení provedeme mnoho výběrů o velikosti 30
# - srovnáme intervalový odhad s reálnou (známou) hodnotou střední hodnoty
# - počet "špatných" intervalů by měl být roven hladině významnosti $\alpha$ (limitně)

pocet_pokusu <- 100 # počet výběrů

n <- 30 # velikost výběru
mu <- 100 # střední hodnota
sigma <- 10 # směrodat. odchyl.

alpha <- 0.05 # hladina významnosti

# příslušné kvantily studentova rozdělení
t_low <- qt(alpha / 2, df = n - 1)
t_high <- qt(1 - alpha / 2, df = n - 1)

# vykreslení skutečné střední hodnoty
plot(c(1, pocet_pokusu), c(mu, mu), type = "l", ylim = c(90, 110))

pocet_neuspesnych <- 0
# cyklus přes jednotlivé výběry
for (i in 1:pocet_pokusu) {
  vyber <- rnorm(n = n, mean = mu, sd = sigma)
  X <- mean(vyber)
  S <- sd(vyber)
  I_dolni <- X - t_high * S / sqrt(n)
  I_horni <- X - t_low * S / sqrt(n)

  # zvolíme barvu vykreslení, podle toho zda IO obsahuje stř. hod.
  if (I_dolni < mu && mu < I_horni) {
    barva <- "blue"
  } else {
    barva <- "red"
    pocet_neuspesnych <- pocet_neuspesnych + 1
  }
  # vykreslíme IO jako vertikální čáru
  lines(c(i, i), c(I_dolni, I_horni), col = barva)
}
paste(
  "alpha = ", alpha, ", relativní četnost něúspěšných IO = ",
  pocet_neuspesnych / pocet_pokusu
)

# ---

# ## 2. Typy intervalových odhadů
# (Ukázky na odhadu střední hodnoty dat z normálního rozdělení.)
# ## Dolní/Levostranný IO
# - $P(M_D^* < \mu) = 1-\alpha$
# - v R **alternative="greater"**

vyber <- rnorm(n = 30, mean = 100, sd = 10)
alpha <- 0.05
t.test(vyber, alternative = "greater", conf.level = 1 - alpha)$conf.int

# ## Horní/Pravostranný IO
# - $P(\mu < M_H^*) = 1-\alpha$
# - v R **alternative="less"**

vyber <- rnorm(n = 30, mean = 100, sd = 10)
alpha <- 0.05
t.test(vyber, alternative = "less", conf.level = 1 - alpha)$conf.int

# ## Oboustranný IO
# - $P(M_D < \mu < M_H) = 1-\alpha$
# - v R **alternative="two.sided"**

vyber <- rnorm(n = 30, mean = 100, sd = 10)
alpha <- 0.05
t.test(vyber, alternative = "two.sided", conf.level = 1 - alpha)$conf.int

# ---

# ## 3. Volba parametru a intervalu
#
# Nejprve podle věcné otázky určíme cílový parametr: například průměr, medián, směrodatnou odchylku
# nebo podíl. Metodu nevybíráme automaticky podle výsledku předběžného testu ani podle „nejkratšího“
# intervalu. Posuzujeme návrh studie, nezávislost, tvar rozdělení, rozsah výběru a citlivost na
# odlehlá pozorování.
#
# ### Střední hodnota a t-interval
#
# T-interval odhaduje populační průměr. Je přesný pro nezávislý výběr z normálního rozdělení a u
# větších výběrů bývá díky centrální limitní větě odolný vůči mírným odchylkám. Q–Q graf a kontext
# pomáhají posoudit výraznou šikmost a odlehlé hodnoty; Shapirův–Wilkův test normalitu nepotvrzuje a
# nemá sloužit jako automatický přepínač metody.

vyber <- rnorm(n = 30, mean = 100, sd = 10)
alpha <- 0.05

# Grafická kontrola tvaru rozdělení
hist(vyber)
qqnorm(vyber)
qqline(vyber)

# exaktně test normality dat
shapiro.test(vyber)$p.value
# vysledná p-hodnota musí být větší než hl. výz. (př. 0.05)

# bodový odhad
mean(vyber)
# IO
t.test(vyber, alternative = "two.sided", conf.level = 1 - alpha)$conf.int

# ### Wilcoxonův interval založený na pořadích
#
# Jednovýběrová Wilcoxonova metoda odhaduje Hodgesův–Lehmannův pseudomedián, tedy parametr polohy
# založený na párových průměrech. Obecně nejde o výběrový ani populační medián. Interpretace jako
# mediánu nebo posunu vyžaduje spojité, přibližně symetrické rozdělení a nezávislá pozorování.
# Symetrii posuzujeme hlavně graficky a věcně; test symetrie ji nemůže dokázat.

vyber <- runif(n = 30, min = 80, max = 120)
alpha <- 0.05

# Grafická kontrola symetrie a tvaru rozdělení
hist(vyber, breaks = 5)
boxplot(vyber, horizontal = TRUE)

# Symetrii nelze testem dokázat; posoudíme graf a věcný kontext.

# bodový odhad
quantile(vyber, probs = 0.5)
median(vyber)
# IO
wilcox.test(vyber,
  alternative = "two.sided", conf.level = 1 - alpha,
  conf.int = TRUE
)$conf.int

# ### Znaménkový interval pro medián
#
# Znaménková metoda cílí na populační medián a používá pouze počty hodnot pod a nad kandidátní
# hodnotou. Vyžaduje nezávislá pozorování; pro přesnou standardní konstrukci předpokládáme spojité
# rozdělení. Při shodách s testovanou hodnotou je nutné uvést způsob jejich zpracování. Metoda je
# použitelná i pro malé výběry, interval však může být široký a jeho dosažitelná spolehlivost je
# diskrétní.

vyber <- rexp(n = 30, rate = 1 / 100)
alpha <- 0.05

# skutečný medián
qexp(p = 0.5, rate = 1 / 100)

# bodový odhad
# quantile(vyber, probs = 0.5)
median(vyber)
# IO

BSDA::SIGN.test(vyber,
  alternative = "two.sided", conf.level = 1 - alpha
)$conf.int

# ## 4. Směrodatná odchylka
#
# Klasický interval pro populační rozptyl, a tedy i směrodatnou odchylku, vychází z chí-kvadrát
# rozdělení a je přesný pouze pro nezávislý výběr z normálního rozdělení. Na odlehlá pozorování a
# nenormalitu je citlivý. Bodovým odhadem směrodatné odchylky je výběrová směrodatná odchylka $S$;
# předpoklad normality posuzujeme graficky a z kontextu, nikoli „potvrzením“ Shapirovým–Wilkovým
# testem.

vyber <- rnorm(n = 30, mean = 100, sd = 10)
alpha <- 0.05

# Grafická kontrola tvaru rozdělení
hist(vyber)
qqnorm(vyber)
qqline(vyber)

# exaktně test normality dat
shapiro.test(vyber)$p.value
# vysledná p-hodnota musí být větší než hl. výz. (př. 0.05)

# bodový odhad
sd(vyber)
# IO

sqrt(EnvStats::varTest(vyber, alternative = "two.sided", conf.level = 1 - alpha)$conf.int)

# #### Přidáme si ruční výpočet:
#
# $$
# \frac{S^2}{\sigma^2} (n-1) \sim \chi^2_{n-1}
# $$
#
# Horní mez:
#
# $$
# P\left(\frac{S^2}{\sigma^2} (n-1) < \chi^{\frac{\alpha}{2}}_{n-1} \right) = \frac{\alpha}{2}
# \quad \Rightarrow \quad
# P\left(\frac{S^2}{\chi^{\frac{\alpha}{2}}_{n-1}} (n-1) < \sigma^2 \right) = \frac{\alpha}{2}
# $$
#
# Dolní mez:
#
# $$
# P\left(\frac{S^2}{\sigma^2} (n-1) > \chi^{1-\frac{\alpha}{2}}_{n-1} \right) = \frac{\alpha}{2}
# \quad \Rightarrow \quad
# P\left(\frac{S^2}{\chi^{1-\frac{\alpha}{2}}_{n-1}} (n-1) > \sigma^2 \right) = \frac{\alpha}{2}
# $$
#
# Dohromady:
#
# $$
# P\left(\frac{S^2}{\chi^{1-\frac{\alpha}{2}}_{n-1}} (n-1) < \sigma^2 <
# \frac{S^2}{\chi^{\frac{\alpha}{2}}_{n-1}} (n-1) \right) = 1 - \alpha
# $$

# ruční výpočet
alpha <- 0.05
n <- 30
S <- sd(vyber)

hor_q <- qchisq(1 - alpha / 2, n - 1)
dol_q <- qchisq(alpha / 2, n - 1)
hor_q
dol_q

sqrt(S^2 * (n - 1) / dol_q)
sqrt(S^2 * (n - 1) / hor_q)

# ## 5. Pravděpodobnost výskytu
#
# Pro nezávislé Bernoulliho pokusy odhadujeme pravděpodobnost $p$ výběrovým podílem $\hat p=x/n$.
# `binom.test()` poskytuje přesný Clopperův–Pearsonův interval pro libovolný rozsah výběru;
# nevyžaduje podmínku velkého $n$. Velkovýběrové intervaly a `prop.test()` používají aproximace,
# jejichž vhodnost závisí na očekávaných počtech úspěchů a neúspěchů. Waldův interval se zvlášť u
# malých četností nedoporučuje.

pi <- 0.3
n <- 60
alpha <- 0.05
vyber <- runif(n = n, min = 0, max = 1) < pi

# ověření předpokladů
p <- mean(vyber)
p
9 / (p * (1 - p))

# bodový odhad
p
# intervalový odhad Clopperův - Pearsonův
celk_pocet <- length(vyber)
pocet_poz <- sum(vyber)
binom.test(
  x = pocet_poz, n = celk_pocet, alternative = "two.sided",
  conf.level = 1 - alpha
)$conf.int

# Intervalový odhad Waldův
dol_q <- qnorm(alpha / 2)
hor_q <- qnorm(1 - alpha / 2)

p - hor_q * sqrt(p * (1 - p) / n) # dolní mez IO
p - dol_q * sqrt(p * (1 - p) / n) # horní mez IO

# Výpočet 11 nejčastěji používaných intervalů spolehlivosti param. bin. rozdělení
# pomocí balíčku binom

binom::binom.confint(n = celk_pocet, x = pocet_poz)

# ## 6. Známá směrodatná odchylka a plánování rozsahu výběru
#
# Známe-li populační směrodatnou odchylku $\sigma$ a předpokládáme nezávislý výběr z normálního
# rozdělení, používáme pro průměr normální kvantily. Oboustranný interval má tvar
# $$
# \bar x \pm z_{1-\alpha/2}\frac{\sigma}{\sqrt n}.
# $$
# Požadujeme-li chybu odhadu nejvýše $E$, musí platit
# $$
# n \geq \left(\frac{z_{1-\alpha/2}\sigma}{E}\right)^2.
# $$
# V R získáme kvantil pomocí `qnorm(1 - alpha / 2)` a vypočtený rozsah vždy zaokrouhlíme nahoru
# funkcí `ceiling()`. Pokud $\sigma$ pouze odhadujeme z pilotních dat, jde o plánovací aproximaci a
# tuto nejistotu je třeba uvést.

# ## 7. Senzitivita a specificita diagnostického testu
#
# Při porovnání testu s referenční metodou rozlišujeme správně pozitivní ($TP$), falešně negativní
# ($FN$), správně negativní ($TN$) a falešně pozitivní ($FP$) výsledky. Senzitivita a specificita
# jsou podmíněné pravděpodobnosti
# $$
# \mathrm{Se}=\frac{TP}{TP+FN}, \qquad
# \mathrm{Sp}=\frac{TN}{TN+FP}.
# $$
# Falešná negativita je $1-\mathrm{Se}$ a falešná pozitivita $1-\mathrm{Sp}$. Každý ukazatel proto
# musí mít správný jmenovatel podle referenčního stavu. Bodový odhad je výběrový podíl a
# `binom.test(x, n, conf.level = ...)` poskytne přesný Clopperův–Pearsonův interval. Výsledky
# předpokládají nezávislé vzorky a spolehlivě určený referenční stav; přenos do jiné populace může
# změnit složení případů i dosaženou přesnost.

# ---

# ### Doplňková diagnostika z původních podkladů
#
# Původní podklady pracovaly také s `lawstat::symmetry.test()`, testem symetrie rozdělení kolem
# neznámého mediánu. Vstupem `x` je číselný výběr; při `boot = TRUE` se p-hodnota odhaduje
# bootstrapem a `B` určuje počet opakování. Symetrie je podstatná například pro interpretaci
# Wilcoxonova znaménkového pořadového testu jako testu mediánu. Nezamítnutí symetrii neprokazuje a
# ani symetrické rozdělení nemusí být normální. V řešeních proto posuzujeme především grafy, tvar a
# charakter dat; samotný diagnostický test neurčuje další postup.
#
# Šikmost a špičatost původní řešení navíc vypisovalo pomocí `moments::skewness()` a
# `moments::kurtosis()`, zavedených v CV6. Jde o popis tvaru, nikoli samostatné ověření normality;
# `kurtosis()` vrací špičatost, pro exces odečítáme 3.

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
# | `qchisq()`, `qt()` | `p`, `df` (stupně volnosti) | Najdeme kritické kvantily pro intervaly
# rozptylu nebo průměru. |
# | `t.test()` | `x`, `alternative` (směr alternativy), `conf.level` (spolehlivost intervalu) |
# Odhadneme průměr t-intervalem a otestujeme hypotézu o střední hodnotě. |
# | `wilcox.test()` | `x`, `alternative` (směr alternativy), `conf.level` (spolehlivost intervalu),
# `conf.int` | Použijeme Wilcoxonův pořadový test a případný interval polohového parametru za jeho
# předpokladů. |
# | `BSDA::SIGN.test()` | `x`, `alternative` (směr alternativy), `conf.level` (spolehlivost
# intervalu) | Použijeme znaménkový test a interval pro medián nezávislého výběru. |
# | `EnvStats::varTest()` | `x`, `alternative` (směr alternativy), `conf.level` (spolehlivost
# intervalu) | Odhadneme či otestujeme rozptyl normální populace. |
# | `binom.test()` | `x`, `n`, `alternative` (směr alternativy), `conf.level` (spolehlivost
# intervalu) | Odhadneme jednu pravděpodobnost přesným intervalem a otestujeme její zadanou hodnotu.
# |
# | `binom::binom.confint()` | `n`, `x` | Porovnáme metody konstrukce intervalu jedné
# pravděpodobnosti. |
# | `cp()` | `x`, `n`, `nazev` | Naše pomocná funkce vrátí odhad a přesný interval podílu s popiskem
# ukazatele. |
# | `shapiro.test()` | `x` | Posoudíme odchylku dat od normality; nezamítnutí není důkazem
# normality. |
# | `addmargins()` | `A` | Doplníme řádkové a sloupcové součty tabulky. |
# | `lapply()` | `X`, `FUN` | Použijeme stejnou funkci na jednotlivé prvky seznamu a vrátíme seznam
# výsledků. |
# | `options()` | `repr.plot.width` | Nastavíme způsob zobrazení, zde šířku grafu v notebooku. |
# | `suppressPackageStartupMessages()` | `expr` | Načteme balíček bez úvodních zpráv, aby byl výklad
# přehlednější. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv8).
#
# ### Úloha 1 — Interval spolehlivosti pro průměr IQ
#
# U náhodného výběru 20 studentů byl zjištěn průměr IQ 110 a výběrová směrodatná odchylka 10. Za
# předpokladu nezávislého výběru z normálního rozdělení s neznámým rozptylem určete 95% interval
# spolehlivosti pro populační průměr.
#
# Použijeme Studentovo rozdělení: $\bar x \pm t_{1-\alpha/2;n-1}s/\sqrt n$. Vyjde přibližně
# $(105{,}3;114{,}7)$ bodu. Interval vyjadřuje nejistotu odhadu populačního průměru, nikoli rozsah
# 95 % individuálních IQ.

alpha <- 0.05
n <- 20
prumer <- 110
s <- 10
t_krit <- qt(1 - alpha / 2, df = n - 1)
io <- prumer + c(-1, 1) * t_krit * s / sqrt(n)
data.frame(odhad = prumer, dolni_mez = io[1], horni_mez = io[2])

# ### Úloha 2 — Doba hraní počítačových her
#
# Soubor `data_hraci2.xlsx` obsahuje celkovou dobu hraní za rok. Pro hráče s Linuxem:
#
# - **a)** určete 90% oboustranný interval pro míru polohy;
#
# - **b)** určete 90% dolní interval;
#
# - **c)** určete 90% horní interval;
#
# - **d)** určete 90% oboustranný interval směrodatné odchylky, jsou-li splněny předpoklady
# normality;
#
# - **e)** určete přesný 90% interval podílu hráčů nad 280 hodin. Poté pro všechny operační systémy
# odhadněte vhodnou míru polohy a její 90% interval.
#
# V datech je 58 hráčů s Linuxem; průměr roku 2018 je 296,6 hodiny, $s=23{,}4$ a 90% interval
# průměru je přibližně $(291{,}5;301{,}8)$. Podíl nad 280 hodin je 0,724 s přesným 90% intervalem
# přibližně $(0{,}612;0{,}819)$.

# Příprava k úloze 2: načteme data a vybereme dobu hraní uživatelů Linuxu v roce 2018.
# Společný výběr vytvoříme jednou, aby všechny části pracovaly se stejnými 58 hráči.
hraci <- readxl::read_excel("data/data_hraci2.xlsx", sheet = "hraci")
linux <- hraci %>%
  filter(system == "Linux") %>%
  pull(odehrane_hod_2018)
data.frame(n = length(linux), prumer = mean(linux), median = median(linux), sd = sd(linux))

# Úloha 2a: určíme 90% oboustranný interval pro střední dobu hraní uživatelů Linuxu.
# Při přibližné normalitě použijeme t-interval pro populační průměr.
t.test(linux, alternative = "two.sided", conf.level = 0.90)$conf.int

# Úloha 2b: určíme 90% dolní interval pro střední dobu hraní uživatelů Linuxu.
# Alternativa „greater“ vrací dolní mez a nekonečnou horní mez.
t.test(linux, alternative = "greater", conf.level = 0.90)$conf.int

# Úloha 2c: určíme 90% horní interval pro střední dobu hraní uživatelů Linuxu.
# Alternativa „less“ vrací záporně nekonečnou dolní mez a konečnou horní mez.
t.test(linux, alternative = "less", conf.level = 0.90)$conf.int

# Úloha 2d: určíme 90% oboustranný interval směrodatné odchylky.
# Za předpokladu normality invertujeme chí-kvadrát rozdělení výběrového rozptylu.
n_linux <- length(linux)
s_linux <- sd(linux)
sqrt(c(
  dolni = (n_linux - 1) * s_linux^2 / qchisq(0.95, n_linux - 1),
  horni = (n_linux - 1) * s_linux^2 / qchisq(0.05, n_linux - 1)
))

# Úloha 2e: určíme přesný 90% interval podílu nad 280 hodin a intervaly polohy podle systému.
# Pro podíl použijeme Clopperův–Pearsonův interval; pro průměry zobrazíme diagnostiku a t-intervaly.
binom.test(sum(linux > 280), length(linux), conf.level = 0.90)$conf.int
par(mfrow = c(1, 1))
boxplot(odehrane_hod_2018 ~ system, data = hraci,
  xlab = "Operační systém", ylab = "Odehraná doba (h)"
)
hraci %>% group_by(system) %>% rstatix::identify_outliers(odehrane_hod_2018)
intervaly_systemu <- lapply(unique(hraci$system), function(system) {
  doba <- hraci$odehrane_hod_2018[hraci$system == system]
  test <- t.test(doba, conf.level = 0.90)
  data.frame(system = system, prumer = mean(doba),
    dolni = test$conf.int[1], horni = test$conf.int[2])
})
bind_rows(intervaly_systemu)

# ### Úloha 3 — Přesnost antigenního testu
#
# Zdroj: doplňkové příklady intervalových odhadů, příklad 4; tabulky z příbalového letáku verze
# CE-inCG REV.02 (13. 1. 2021). Jde o historické podklady k výpočtu, nikoli o doporučení konkrétního
# testu.
#
# | Antigen | PCR pozitivní | PCR negativní |
# | --- | ---: | ---: |
# | Pozitivní | 231 | 1 |
# | Negativní | 12 | 264 |
#
# V podskupině PCR pozitivních s Ct ≤ 32 byl antigen pozitivní u 227 a negativní u 8 osob. Pro Ct ≤
# 25 šlo o 202 pozitivních a 3 negativní výsledky antigenu. Leták uvádí:
#
# | Ukazatel | Odhad (%) | Uvedený 95% interval (%) |
# | --- | ---: | ---: |
# | Senzitivita | 95,06 | 91,57–97,15 |
# | Specificita | 99,62 | 97,89–99,93 |
# | Senzitivita při Ct ≤ 32 | 96,60 | 93,43–98,27 |
# | Senzitivita při Ct ≤ 25 | 98,54 | 95,79–99,50 |
#
# - **a)** Doplňte součty první tabulky a srozumitelně popište výsledky studie s 508 vzorky.
# - **b)** Určete bodové odhady senzitivity a specificity a přesné 95% Clopperovy–Pearsonovy
# intervaly; porovnejte je s letákem.
# - **c)** Totéž proveďte pro falešnou pozitivitu mezi PCR negativními a falešnou negativitu mezi
# PCR pozitivními.
# - **d)** Určete senzitivitu antigenu a její interval v obou podskupinách podle Ct.
# - **e)** Posuďte přenos těchto výsledků na bezpříznakový screening.
# - **f)** Která podskupina ve zdrojovém příkladu slouží jako pracovní vymezení „superpřenašečů“?
# - **g)** Odhadněte podíl falešně negativních výsledků antigenu v této podskupině, včetně
# intervalu.
#
# **Postup.** Vždy nejprve určíme správný jmenovatel podle podmínky. Senzitivita i falešná
# negativita pro Ct ≤ 25 mají jmenovatel $202+3=205$. Podmínkou interpretace je nezávislý výběr a
# referenční stav určený PCR. Ze studie nelze bez dalšího vyvozovat stejnou přesnost v jiné
# populaci. Ct ≤ 25 zde slouží jako pracovní vymezení skupiny; samotná tabulka neurčuje skutečnou
# přenosnost každé osoby. Bodové odhady souhlasí s letákem; rozdíly mezí intervalů je nutné
# posuzovat s ohledem na použitou konstrukci.

# Příprava k úloze 3: zapíšeme tabulku antigenního a PCR testu a funkci pro přesný interval.
# Společná funkce vždy používá počet sledovaných jevů a správný podmíněný jmenovatel.
alpha <- 0.05
tabulka_antigen <- matrix(c(231, 1, 12, 264), nrow = 2, byrow = TRUE,
  dimnames = list(antigen = c("pozitivní", "negativní"),
    PCR = c("pozitivní", "negativní")))
cp <- function(x, n, nazev) {
  bt <- binom.test(x, n, conf.level = 1 - alpha)
  data.frame(ukazatel = nazev, odhad = x / n,
    dolni = bt$conf.int[1], horni = bt$conf.int[2])
}

# Úloha 3a: doplníme součty tabulky a popíšeme 508 vyšetřených vzorků.
# Okrajové součty ukážou počty podle antigenu i referenční PCR klasifikace.
addmargins(tabulka_antigen)
cat("Z 508 vzorků bylo PCR pozitivních 243 a PCR negativních 265; antigen označil 232 vzorků pozitivně.\n")

# Úloha 3b: odhadneme senzitivitu a specificitu včetně přesných 95% intervalů.
# Jmenovatelem jsou postupně všechny PCR pozitivní a všechny PCR negativní vzorky.
bind_rows(cp(231, 243, "senzitivita antigenu"), cp(264, 265, "specificita antigenu"))

# Úloha 3c: odhadneme falešnou pozitivitu a falešnou negativitu včetně 95% intervalů.
# Falešnou pozitivitu podmiňujeme negativní PCR a falešnou negativitu pozitivní PCR.
bind_rows(cp(1, 265, "falešně pozitivní výsledek"), cp(12, 243, "falešně negativní výsledek"))

# Úloha 3d: určíme senzitivitu antigenu v podskupinách Ct nejvýše 32 a Ct nejvýše 25.
# V každé podskupině dělíme počtem všech PCR pozitivních osob daného Ct rozsahu.
bind_rows(cp(227, 235, "senzitivita antigenu, Ct ≤ 32"), cp(202, 205, "senzitivita antigenu, Ct ≤ 25"))

# Úloha 3e: posoudíme přenos výsledků na bezpříznakový screening.
# Studie nepopisuje cílovou populaci, proto přenos bez údajů o výběru a prevalenci nedoložíme.
cat("Přenos na bezpříznakový screening nelze z této tabulky doložit; potřebujeme reprezentativní výběr cílové populace.\n")

# Úloha 3f: určíme pracovní vymezení skupiny označené ve zdroji jako „superpřenašeči“.
# Zdrojový příklad tímto názvem označuje PCR pozitivní podskupinu s Ct nejvýše 25.
cat("Pracovní vymezení ve zdroji: PCR pozitivní osoby s Ct ≤ 25.\n")

# Úloha 3g: odhadneme falešnou negativitu antigenu ve skupině s Ct nejvýše 25.
# Ze 205 osob byly falešně negativní 3; použijeme přesný 95% binomický interval.
cp(3, 205, "falešná negativita při Ct ≤ 25")

# ## Původní ze sbírky
# ### Příklad 1.
# Při kontrolních zkouškách 16 žárovek byl stanoven odhad střední hodnoty $\bar x$ = 3 000 hodin a
# směrodatné odchylky s = 20 hodin jejich životnosti. Za předpokladu, že životnost žárovky má
# normální rozdělení, určete 90% intervalový odhad pro parametry µ a σ

# Odhadujeme stř.hodnotu a směr.odchylku životnosti žárovek
# Součástí zadání je informace o normalitě dat

n <- 16 # rozsah souboru
x_bar <- 3000 # hodin.... průměr (bodový odhad střední hodnoty)
s <- 20 # hodin.... výběrová směrodatná odchylka (bodový odhad sm. odchylky)
alpha <- 0.1 # hladina významnosti (spolehlivost 1-alpha = 0.9)

# Oboustranný intervalový odhad střední hodnoty
dol_q <- qt(alpha / 2, n - 1)
hor_q <- qt(1 - alpha / 2, n - 1)

x_bar - hor_q * s / sqrt(n) # dolní mez IO
x_bar - dol_q * s / sqrt(n) # horní mez IO

# Oboustranný intervalový odhad směrodatné odchylky
dol_q <- qchisq(alpha / 2, n - 1)
hor_q <- qchisq(1 - alpha / 2, n - 1)

sqrt((n - 1) * s^2 / hor_q) # dolní mez IO
sqrt((n - 1) * s^2 / dol_q) # horní mez IO

# ### Příklad 2.
# Hloubka moře se měří přístrojem, jehož systematická chyba je rovna nule a náhodné chyby mají
# normální rozdělení se směrodatnou odchylkou 20 m. Kolik nezávislých měření je třeba provést, aby s
# pravděpodobností 95 % stanovila hloubku s chybou menší než 10 m?

# Určujeme odhad potřebného rozsahu výběru (počtu potřebnych měření)

# Předpokládáme normalitu dat, se známým rozpylem (dle zadání)

sigma <- 20 # metrů .... známá směrodatná odchylka
alpha <- 0.05 # hladina významnosti (spolehlivost 1-alpha = 0.95)
delta <- 10 # metrů ... přípustná chyba měření

# Odhad rozsahu výběru
# Y = delta/sigma*sqrt(n) ~ N(0,1), delta = X-mu
# P(Y > Z_(1-alpha/2)) = alpha/2

(qnorm(1 - alpha / 2) * sigma / delta)^2

# ### Příklad 3.
# Jaký musí být počet pozorování, jestliže chceme s pravděpodobností 0,95 stanovit průměrnou hodnotu
# hemoglobinu u novorozenců s chybou nejvýše 1,0 $g/l$. Populační rozptyl hodnot se
# odhaduje hodnotou 46,0 $g^2/l^2$.

# Určujeme odhad potřebného rozsahu výb. (počtu novorozenců, které musíme testovat)

# Předpokládáme normalitu dat, bez tohoto předpokladu je příklad neřešitelný

sigma <- sqrt(46) # g/l .... známá směrodatná odchylka
alpha <- 0.05 # hladina významnosti (spolehlivost 1-alpha = 0.95)
delta <- 1 # g/l ... přípustná chyba měření

# Odhad rozsahu výběru
# Y = delta/sigma*sqrt(n) ~ N(0,1), delta = X-mu
# P(Y > Z_(1-alpha/2)) = alpha/2

(qnorm(1 - alpha / 2) * sigma / delta)^2

# ### Příklad 4.
# Úkolem je určit průměrnou hladinu cholesterolu v séru v určité populaci mužů. V náhodném výběru
# (pocházejícím z normálního rozdělení ) 25 mužů je výběrový průměr 6,3 mmol/l a výběrová směrodatná
# odchylka 1,3 mmol/l.

# Odhadujeme střední hladinu cholesterolu v séru
# Předpokládáme normalitu dat (dle zadání)

n <- 25 # rozsah souboru
x_bar <- 6.3 # mmol/l .... průměr (bodový odhad střední hodnoty)
s <- 1.3 # mmol/l .... výběrová směr. odchylka (bodový odhad sm. odchylky)
alpha <- 0.05 # hladina významnosti (spolehlivost 1-alpha = 0.95)

# Oboustranný intervalový odhad střední hodnoty
dol_q <- qt(alpha / 2, n - 1)
hor_q <- qt(1 - alpha / 2, n - 1)

x_bar - hor_q * s / sqrt(n) # dolní mez IO
x_bar - dol_q * s / sqrt(n) # horní mez IO

# ### Příklad 5.
# Předpokládejme, že v náhodném výběru 200 mladých mužů má 120 z nich vyšší než doporučenou hladinu
# cholesterolu v séru. Určete 95% interval spolehlivosti pro procento mladých mužů
# s vyšší hladinou cholesterolu v populaci.

# Odhadujeme podíl mužů s vyšší hladinou cholesterolu v celé populaci,
# tj. pravděpodobnost, že náhodně vybraný muž bude mít vyšší hladinu cholesterolu

n <- 200 # rozsah souboru
x <- 120 # počet "úspěchů"
p <- x / n # relativní četnost (bodový odhad pravděpodobnosti)
p
alpha <- 0.05 # hladina významnosti (spolehlivost 1-alpha = 0.95)

# Ověření předpokladů
9 / (p * (1 - p))

# Oboustranný Clopperův - Pearsonův (exaktní) int.ý odhad param. binom. rozdělení
binom.test(x, n, alternative = "two.sided", conf.level = 0.95)$conf.int

# Waldův (asymptotický) odhad (z-statistika) - aprox. normálním rozdělením dle CLV
dol_q <- qnorm(alpha / 2)
hor_q <- qnorm(1 - alpha / 2)

p - hor_q * sqrt(p * (1 - p) / n) # dolní mez IO
p - dol_q * sqrt(p * (1 - p) / n) # horní mez IO

# ### Příklad 6.
# V rámci výzkumné studie pracujeme s náhodným výběrem 70 žen z české populace. U každé z žen byl
# změřen hemoglobin s přesností 0,1 g/100 ml. Naměřené hodnoty jsou v uvedeny v souboru
# `data/intervalove_odhady.xlsx` na stránce `Hemoglobin`. Nalezněte 95% intervalové odhady
# směrodatné odchylky a střední hodnoty hemoglobinu v populaci českých žen. (Normalitu ověřte na
# základě exploračních grafů.)

# Odhadujeme střední hodnotu a směrodatnou odchylku hemoglobinu v séru

# Načtení dat z xlsx souboru (pomoci balíčku readxl)
hem <- readxl::read_excel("data/intervalove_odhady.xlsx",
  sheet = "Hemoglobin"
)
colnames(hem) <- "hodnoty"
head(hem)

# Explorační analýza - Zhodnocení OP
boxplot(hem$hodnoty)

# ověření normality: exaktně - test normality.
# ověříme Shapirovým . Wilkovým testem.
shapiro.test(hem$hodnoty)$p.value
# Na hl. významnosti 0.05

# 95% oboustranný intervalový odhad střední hodnoty
mean(hem$hodnoty)
t.test(hem$hodnoty, alternative = "two.sided", conf.level = 0.95)$conf.int

## 95% oboustranný intervalový odhad směrodatné odchylky
sd(hem$hodnoty)

IO_rozptyl <- EnvStats::varTest(hem$hodnoty, alternative = "two.sided", conf.level = 0.95)$conf.int

sqrt(IO_rozptyl)

# jaká je přesnost zaokrouhlení (pro intervalové odhady)?
length(hem$hodnoty)

# ### Příklad 7.
# V datovém souboru `data/pr7.xlsx` naleznete měření hluku způsobeného větrákem počítače [dB].
# Spočtěte 95% intervalový odhad průměrného hluku a 95% intervalový odhad variability hluku.

# načtení dat
data <- readxl::read_excel("data/pr7.xlsx")
head(data)

# zhodnocení OP
boxplot(data$dB)

# odstranění OP
data_op <- data %>% rstatix::identify_outliers(dB)
data_op

data <- data %>% mutate(dBOP = ifelse(ID %in% data_op$ID, NA, dB))
boxplot(data$dBOP)

# test normality exaktně
shapiro.test(data$dBOP)$p.value

# bodový a intervalový odhad střední hodnoty
mean(data$dBOP, na.rm = TRUE)

t.test(data$dBOP, alternative = "two.sided", conf.level = 0.95)$conf.int

# bodový a intervalový odhad směrodatné odchylky
sd(data$dBOP, na.rm = TRUE)

IOvar <- EnvStats::varTest(data$dBOP, alternative = "two.sided", conf.level = 0.95)$conf.int
sqrt(IOvar)

# na jakou přesnost můžeme zaokrouhlit?
sum(!is.na(data$dBOP))

# ### Příklad 8.
# V datovém souboru `data/pr8.xlsx` naleznete měření doby do poruchy elektrické součástky [h].
# Spočtěte 99% intervalový odhad průměrné životnosti daného typu součástky.

# načtení dat
data <- readxl::read_excel("data/pr8.xlsx")
head(data)

# vizualizace a ověření OP
boxplot(data$cas_h)

# jedná se skutečně o OP? nebo rozdělení je "odlišné" od normálního?
# např. exponenciální...

hist(data$cas_h)
# dle histogramu to vypadá, že data pocházejí z exponenciálního rozdělení
# tedy identifikované "OP" jsou ve skutečnosti "správná" data

# Primárním cílovým parametrem v zadání je **průměr**. Histogram ukazuje výraznou pravostrannou
# šikmost, takže přesnost t-intervalu založená na normalitě zde není zaručena. Pro 30 nezávislých
# pozorování jej použijeme jako přibližný interval pro průměr a výsledek interpretujeme s výraznou
# výhradou k tvaru rozdělení. Medián odpovídá jiné otázce a uvádíme jej pouze jako doplňkovou
# robustní charakteristiku.

# Příklad 8: odhadneme průměrnou životnost a její 99% interval podle zadání.
# T-interval je při normalitě přesný; zde jej při n = 30 používáme jako aproximaci pro průměr navzdory šikmosti.
prumer_zivotnosti <- mean(data$cas_h)
interval_prumeru <- t.test(data$cas_h, alternative = "two.sided", conf.level = 0.99)$conf.int
prumer_zivotnosti
interval_prumeru

# Volitelná odlišná otázka: odhad mediánu životnosti a jeho 99% znaménkový interval.
# Tento interval je vhodný pro medián šikmého rozdělení, ale nenahrazuje požadovaný interval průměru.
median(data$cas_h)
BSDA::SIGN.test(data$cas_h, alternative = "two.sided", conf.level = 0.99)$conf.int

# na jakou přesnost můžeme zaokrouhlit?
length(data$cas_h)
sd(data$cas_h)
