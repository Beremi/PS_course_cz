# Generováno z CV7/vyberove_charakteristiky.ipynb. Upravujte zdrojový notebook.


# # Cvičení 7 — Výběrové charakteristiky
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková
#
# Rozlišíme rozdělení jednotlivého pozorování, výběrového průměru a součtu. Předpoklady modelu
# určují, zda je výpočet přesný, nebo přibližný.

# ## Rozdělení výběrových charakteristik
#
# Nechť $X_1,\ldots,X_n$ je nezávislý výběr ze stejného normálního rozdělení $N(\mu,\sigma^2)$, kde
# $\sigma>0$ a $n\geq2$. Označíme $\bar X$ výběrový průměr a $S^2=\sum_i(X_i-\bar X)^2/(n-1)$
# výběrový rozptyl.
#
# ### Chí-kvadrát rozdělení
#
# Pro odhady a testy rozptylu používáme vztah
# $$\frac{(n-1)S^2}{\sigma^2}\sim\chi^2_{n-1}.$$
# Parametr je počet stupňů volnosti. Vztah je přesný při uvedené normalitě a nezávislosti.

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

n <- 5 # počet stupňů volnosti
x <- seq(from = 0, to = 30, by = 0.01) # osa x
fx <- dchisq(x = x, df = n) # hustota pravděpodobnosti chí-kvad. rozdělení

plot(x, fx, type = "l")

Fx <- pchisq(q = x, df = n) # distrib. fce. chí-kvad. rozdělení

plot(x, Fx, type = "l")

# ### Studentovo rozdělení
#
# Při neznámém rozptylu normální populace platí
# $$\frac{\bar X-\mu}{S/\sqrt n}\sim t_{n-1}.$$
# Tento vztah využíváme při konstrukci intervalu spolehlivosti pro $\mu$ a při testování hypotéz.
# Neznámou populační směrodatnou odchylku nelze prostě nahradit pozorovanou $S$ a tím určit přesné
# rozdělení samotného $\bar X$. S rostoucím počtem stupňů volnosti se Studentovo rozdělení blíží
# $N(0,1)$.

n <- 5 # počet stupňů volnosti
x <- seq(from = -3, to = 3, by = 0.01) # osa x
fx <- dt(x = x, df = n) # hustota pravděpodobnosti studentova rozdělení

plot(x, fx, type = "l")

fnorm <- dnorm(x, mean = 0, sd = 1) # hodnoty norm. normálního roz.
lines(x, fnorm, col = "red") # do posledního grafu

Fx <- pt(q = x, df = n) # distribuční funkce studentova rozdělení

plot(x, Fx, type = "l")

Fnorm <- pnorm(x, mean = 0, sd = 1) # hodnoty norm. normálního roz.
lines(x, Fnorm, col = "red") # do posledního grafu

# ### Fisherovo–Snedecorovo rozdělení
#
# - **Použití**: k testování shody rozptylů
# $$\frac{S_1^2 / \sigma_1^2}{S_2^2 / \sigma_2^2} \sim F_{n_1 - 1, n_2 - 1}$$
# - $S_1^2$ a $S_2^2$ jsou výběrové rozptyly
# - $\sigma_1^2$ a $\sigma_2^2$ jsou skutečné rozptyly
# - $n_1$ a $n_2$ jsou počty prvků v obou výběrech
#
# Oba výběry jsou navzájem nezávislé a každý pochází z normální populace s kladným rozptylem.

n <- 5 # počet stupňů volnosti výběr. 1
m <- 6 # počet stupňů volnosti výběr. 2
x <- seq(from = 0, to = 10, by = 0.01) # osa x
fx <- df(x = x, df1 = n, df2 = m) # hustota pravděpodobnosti Fisherova–Snedecorova rozdělení

plot(x, fx, type = "l")

Fx <- pf(q = x, df1 = n, df2 = m) # distribuční funkce pravděpodobnosti Fisherova–Snedecorova rozdělení

plot(x, Fx, type = "l")

# ## Průměr z normálního rozdělení
#
# Pro nezávislé stejně rozdělené veličiny $X_i\sim N(\mu,\sigma^2)$ platí přesně
# $$\bar X\sim N(\mu,\sigma^2/n),\qquad \sum_iX_i\sim N(n\mu,n\sigma^2).$$
# Výběrový průměr je náhodná veličina: při opakování výběru se jeho hodnota mění. Simulace tento
# vztah ilustruje, není jeho důkazem. Funkce `rnorm(n, mean, sd)` generuje `n` hodnot; argument `sd`
# je směrodatná odchylka, nikoli rozptyl.

set.seed(123)
velikost_vyberu <- 30
mu <- 10
sigma <- 3
nahodny_vyber <- rnorm(n = velikost_vyberu, mean = mu, sd = sigma)
nahodny_vyber

mean(nahodny_vyber)
sd(nahodny_vyber)

# #### Náhodná veličina: průměr hodnot

pocet_vyberu <- 1000
prumery <- numeric(pocet_vyberu) # numeric vyrobi vektor 0
smerodatne_odchylky <- numeric(pocet_vyberu)
for (i in 1:pocet_vyberu) {
  nahodny_vyber <- rnorm(n = velikost_vyberu, mean = mu, sd = sigma)
  prumery[i] <- mean(nahodny_vyber)
  smerodatne_odchylky[i] <- sd(nahodny_vyber)
}

hist(prumery)

qqnorm(prumery)
qqline(prumery)

mean(prumery)
sd(prumery)
sigma / sqrt(velikost_vyberu)

# ## Průměr z rovnoměrného rozdělení
#
# Funkce `runif(n, min, max)` generuje rovnoměrně rozdělené hodnoty. Pro $X_i\sim U(a,b)$ platí
# $\mu=(a+b)/2$ a $\sigma^2=(b-a)^2/12$. Jejich průměr nemá pro konečný výběr přesně normální
# rozdělení. Centrální limitní věta ale pro nezávislé stejně rozdělené veličiny s konečným kladným
# rozptylem dává při rostoucím $n$ normální aproximaci standardizovaného průměru. Její přesnost
# závisí na rozdělení a na sledované části ocasu.

velikost_vyberu <- 30
a <- 1
b <- 7
nahodny_vyber <- runif(n = velikost_vyberu, min = a, max = b)
# nahodny_vyber

hist(nahodny_vyber)
qqnorm(nahodny_vyber)
qqline(nahodny_vyber)

mu <- (a + b) / 2
mu
mean(nahodny_vyber)
sigma <- sqrt((b - a)^2 / 12)
sigma
sd(nahodny_vyber)

# #### Náhodná veličina: průměr hodnot

pocet_vyberu <- 1000
prumery <- numeric(pocet_vyberu)
smerodatne_odchylky <- numeric(pocet_vyberu)
for (i in 1:pocet_vyberu) {
  nahodny_vyber <- runif(n = velikost_vyberu, min = a, max = b)
  prumery[i] <- mean(nahodny_vyber)
  smerodatne_odchylky[i] <- sd(nahodny_vyber)
}

hist(prumery)

qqnorm(prumery)
qqline(prumery)

mean(prumery)
sd(prumery)
sigma / sqrt(velikost_vyberu)

# ## Centrální limitní věta a normální aproximace
#
# Pro nezávislé stejně rozdělené veličiny s konečnou střední hodnotou $\mu$ a konečným kladným
# rozptylem $\sigma^2$ mají průměr a součet charakteristiky
# $$
# E(\bar X)=\mu,\quad D(\bar X)=\frac{\sigma^2}{n},\qquad
# E\!\left(\sum_iX_i\right)=n\mu,\quad D\!\left(\sum_iX_i\right)=n\sigma^2.
# $$
# Jsou-li původní veličiny normální, jsou tato rozdělení normální přesně. Jinak centrální limitní
# věta dává pro dostatečně velké $n$ aproximaci; její kvalita závisí na původním rozdělení a bývá
# horší v krajních ocasech. Z pouhé střední hodnoty a směrodatné odchylky proto nelze určit
# pravděpodobnost jednotlivého pozorování.
#
# Pro počet úspěchů $Y\sim\operatorname{Bi}(n,p)$ platí $E(Y)=np$ a $D(Y)=np(1-p)$. Pokud jsou $np$
# i $n(1-p)$ dostatečně velké, můžeme použít normální aproximaci
# $$
# Y\approx N\bigl(np,np(1-p)\bigr).
# $$
# Při převodu celočíselné meze použijeme korekci na spojitost: například $P(Y\leq k)$ aproximujeme
# hodnotou $P(Z\leq k+0{,}5)$. Pro výběrový podíl $\hat p=Y/n$ je směrodatná odchylka
# $\sqrt{p(1-p)/n}$. Přesný výpočet pomocí binomické distribuční funkce použijeme jako referenci,
# kdykoli je dostupný.
#
# Pravděpodobnosti výběrového rozptylu založené na $\chi^2$ vztahu jsou přesné pouze pro nezávislý
# výběr z normální populace. Pozorovanou výběrovou odchylku nelze bez dalšího dosadit za neznámou
# populační odchylku a výsledek označit za přesný; takové dosazení je dodatečný modelový odhad.

# ## Nové funkce R v tomto cvičení
#
# Přehled uvádí funkce použité nebo definované v tomto notebooku, které se neobjevily v žádném
# předchozím cvičení. Více notebooků téhož týdne porovnáváme se stejnými předchozími týdny; lokální
# pomocné funkce uvádíme při jejich nové definici.
#
# U společného řádku jsou uvedeny argumenty používané alespoň u jedné z funkcí. Znak `…` označuje
# předávané hodnoty, sloupce či výrazy. Nejde o úplný seznam všech možností funkcí.
#
# | Funkce | Používané parametry | K čemu ji použijeme |
# | --- | --- | --- |
# | `dchisq()`, `df()`, `dt()` | `x`, `df` (stupně volnosti), `df1` (čitatelové stupně volnosti),
# `df2` (jmenovatelové stupně volnosti) | Vykreslíme hustotu chí-kvadrát, Studentova nebo
# Fisherova–Snedecorova rozdělení. |
# | `pchisq()`, `pf()`, `pt()` | `q`, `df` (stupně volnosti), `lower.tail` (levý / pravý chvost),
# `df1` (čitatelové stupně volnosti), `df2` (jmenovatelové stupně volnosti) | Vypočteme kumulativní
# pravděpodobnosti nebo chvosty rozdělení výběrových charakteristik. |
# | `pravdepodobnost_jednotlivec()` | `sigma` | Vyjádříme pravděpodobnost přežití jednotlivce jako
# funkci neznámé populační odchylky. |
# | `pravdepodobnost_prumer()` | `sigma`, `n` | Vyjádříme pravděpodobnost pro výběrový průměr v
# závislosti na odchylce a rozsahu. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv7).
#
# U jednotlivých úloh výslovně uvádíme modelové předpoklady.

# ### 1. Délka života mouchy
#
# Délka života má střední hodnotu 28 dní a směrodatnou odchylku 2 dny.
#
# - **a)** Určete pravděpodobnost přežití 30 dní.
#
# - **b)** Určete pravděpodobnost, že průměrná délka života 40 nezávisle vybraných much bude mezi 29
# a 31 dny.
#
# - **c)** Nyní předpokládejte normální rozdělení se střední hodnotou 28 dní, neznámou populační
# směrodatnou odchylkou a očekávanou výběrovou směrodatnou odchylkou přibližně 2 dny. Co lze říci o
# pravděpodobnosti průměru 20 much mezi 29 a 31 dny?
#
# **Postup řešení.**
#
# - **a)** Ze dvou momentů nelze pravděpodobnost určit.
#
# - **b)** Při nezávislosti použijeme CLT, tedy přibližný výpočet.
#
# - **c)** Údaj o výběrové odchylce neurčuje přesnou populační hodnotu. Následující dosazení
# $\sigma\approx2$ je pouze orientační modelový odhad; Studentovo rozdělení pivotu není rozdělením
# samotného průměru.

# a) Určete pravděpodobnost, že moucha přežije 30 dní.
# Střední hodnota a odchylka neurčují celé rozdělení; přesnou pravděpodobnost nelze určit.

# b) Určete pravděpodobnost průměru 40 much mezi 29 a 31 dny.
# Pro nezávislé životnosti použijeme normální aproximaci průměru s odchylkou 2/sqrt(40).
pnorm(31, 28, 2 / sqrt(40)) - pnorm(29, 28, 2 / sqrt(40))

# c) Posuďte průměr 20 much při neznámé populační odchylce.
# Přesný výsledek neznáme. Dosazení sigma = 2 je pouze orientační modelový odhad.
pnorm(31, 28, 2 / sqrt(20)) - pnorm(29, 28, 2 / sqrt(20))

# ### 2. Délka života komára
#
# Životnost má normální rozdělení se střední hodnotou 7 dní.
#
# - **a)** Jaká je pravděpodobnost přežití 9 dní?
#
# - **b)** Jaká je pravděpodobnost, že průměr 20 nezávislých životností překročí 9 dní?
#
# - **c)** Pro výběr 20 komárů lze očekávat výběrovou směrodatnou odchylku asi 1 den.
#
# - **d)** Totéž pro 40 komárů. Jak chybějící rozptyl ovlivní odpověď?
#
# **Postup řešení.** a)–b) Bez populační směrodatné odchylky nelze dát číselný výsledek. Vyjádříme
# jej funkcí $\sigma$. c)–d) Při orientačním dosazení $\sigma=1$ dostaneme níže uvedené odhady;
# očekávaná výběrová odchylka sama neurčuje přesnou pravděpodobnost.

# a) Určete pravděpodobnost přežití komára déle než 9 dní.
# Bez populační odchylky nelze dát číslo; pravý chvost vyjádříme jako funkci sigma.
pravdepodobnost_jednotlivec <- function(sigma) pnorm(9, 7, sigma, lower.tail = FALSE)

# b) Určete pravděpodobnost průměru 20 životností nad 9 dní.
# Odchylka průměru je sigma/sqrt(n); pro bod b dosazujeme n = 20.
pravdepodobnost_prumer <- function(sigma, n) pnorm(9, 7, sigma / sqrt(n), lower.tail = FALSE)

# c) Posuďte průměr 20 komárů s očekávanou výběrovou odchylkou asi 1 den.
# Dosazení sigma = 1 je dodatečný předpoklad, nikoli přesně známá populační odchylka.
pravdepodobnost_prumer(1, 20)

# d) Proveďte stejný orientační výpočet pro 40 komárů.
# Větší rozsah snižuje odchylku průměru; stále podmiňujeme výsledek dosazením sigma = 1.
pravdepodobnost_prumer(1, 40)

# ### 3. Opravy stroje
#
# Doba do objevení a odstranění poruchy má střední hodnotu 40 minut a směrodatnou odchylku 30 minut.
#
# - **a)** Určete pravděpodobnost, že první oprava překročí hodinu.
#
# - **b)** Že průměr 100 oprav nepřekročí hodinu.
#
# - **c)** Že součet 100 oprav nepřekročí 65 hodin.
#
# - **d)** Určete dobu, kterou součet nepřekročí s pravděpodobností 0,95.
#
# **Postup řešení.**
#
# - **a)** Bez rozdělení jednotlivé doby nelze určit. b)–d) Při nezávislosti a stejném rozdělení
# oprav použijeme normální aproximaci součtu. Vstupní jednotky jsou minuty.

# a) Určete pravděpodobnost, že první oprava překročí hodinu.
# Ze střední hodnoty a odchylky bez znalosti rozdělení pravděpodobnost neurčíme.

# b) Určete pravděpodobnost průměru 100 oprav nejvýše hodinu.
# Použijeme CLT pro nezávislé stejně rozdělené doby; hodina je 60 minut.
pnorm(60, 40, 30 / sqrt(100))

# c) Určete pravděpodobnost součtu 100 oprav nejvýše 65 hodin.
# Součet má střední hodnotu 100*40 a odchylku sqrt(100)*30 minut; aproximujeme normálně.
pnorm(65 * 60, 100 * 40, sqrt(100) * 30)

# d) Určete 95% kvantil celkové doby 100 oprav.
# Použijeme kvantil normální aproximace a minuty převedeme na hodiny.
qnorm(0.95, 100 * 40, sqrt(100) * 30) / 60

# ### 4. Tržby
#
# Denní tržba má normální rozdělení se střední hodnotou 15 000 Kč a směrodatnou odchylkou 2 000 Kč.
# Určete pravděpodobnost, že
#
# - **a)** tržba nedosáhne 15 500 Kč,
#
# - **b)** průměr za 60 dní přesáhne 14 500 Kč,
#
# - **c)** součet za 60 dní přesáhne 880 000 Kč.
#
# **Postup řešení.** Předpokládáme nezávislé stejně rozdělené denní tržby. Normální rozdělení součtu
# a průměru je pak přesné.

# a) Určete pravděpodobnost denní tržby pod 15 500 Kč.
# Dosadíme do distribuční funkce zadaného normálního rozdělení.
pnorm(15500, 15000, 2000)

# b) Určete pravděpodobnost průměru za 60 dní nad 14 500 Kč.
# Při nezávislosti je průměr normální s odchylkou 2000/sqrt(60); počítáme pravý chvost.
pnorm(14500, 15000, 2000 / sqrt(60), lower.tail = FALSE)

# c) Určete pravděpodobnost součtu tržeb nad 880 000 Kč.
# Součet nezávislých normálních tržeb má odchylku sqrt(60)*2000.
pnorm(880000, 60 * 15000, sqrt(60) * 2000, lower.tail = FALSE)

# ### 5. Spotřeba vody
#
# Denní spotřeba domácnosti má střední hodnotu 250 litrů a směrodatnou odchylku 45 litrů.
#
# - **a)** Jaká je pravděpodobnost, že součet spotřeb 50 nezávislých domácností nepřesáhne 12 000
# litrů?
#
# - **b)** Pokud má spotřeba navíc normální rozdělení, jaká je pravděpodobnost výběrové směrodatné
# odchylky větší než 50 litrů?
#
# **Postup řešení.** V bodě
#
# - **a)** použijeme CLT; v bodě
#
# - **b)** přesné chí-kvadrát rozdělení při normalitě.

# a) Určete pravděpodobnost součtu spotřeb 50 domácností do 12 000 litrů.
# Při nezávislosti použijeme CLT pro součet, jehož odchylka je sqrt(50)*45.
pnorm(12000, 50 * 250, sqrt(50) * 45)

# b) Určete pravděpodobnost výběrové odchylky nad 50 litrů.
# Za dodatečné normality má (n-1)*S^2/sigma^2 chí-kvadrát rozdělení se 49 stupni volnosti.
pchisq(49 * 50^2 / 45^2, df = 49, lower.tail = FALSE)

# ### 6. Klíčivost
#
# Každé z 200 semínek nezávisle vyklíčí s pravděpodobností 0,81. Jaká je pravděpodobnost, že vyklíčí
# alespoň 75 %? Řešte přesně a normální aproximací.
#
# **Postup řešení.** Alespoň 75 % znamená nejméně 150 semínek. Při normální aproximaci použijeme
# korekci na spojitost: hranici 149,5.

# a) Určete přesně pravděpodobnost vyklíčení alespoň 75 % semínek.
# Počet má binomické rozdělení; alespoň 150 je doplněk hodnot do 149.
pbinom(149, size = 200, prob = 0.81, lower.tail = FALSE)

# b) Určete tutéž pravděpodobnost normální aproximací.
# Použijeme střední hodnotu np, rozptyl np(1-p) a korekci na spojitost 149,5.
pnorm(149.5, 200 * 0.81, sqrt(200 * 0.81 * 0.19), lower.tail = FALSE)

# ## Původní ze sbírky
# ### Příklad 1.
# Zatížení letadla s 64 místy nemá překročit 6 000 kg. Jaká je pravděpodobnost, že při plném
# obsazení bude tato hodnota překročena, má-li hmotnost cestujícího střední hodnotu 90 kg a
# směrodatnou odchylku 10 kg?
# Předpokládáme nezávislé hmotnosti; bez znalosti jejich rozdělení jde o normální aproximaci součtu.

# X...hmotnost 64 cestujících
# X ~ N(64*90; 64*100)
# P(X > 6000) = 1 - F(6000)

1 - pnorm(q = 6000, mean = 64 * 90, sd = sqrt(64 * 100))

# ### Příklad 2.
# Zásilka obsahuje 300 výrobků určitého typu. Je známo, že pravděpodobnost zhotovení vadného výrobku
# tohoto typu je 0,04.
#
# **a)**
# Odhadněte pravděpodobnost, že absolutní odchylka podílu vadných výrobků v zásilce od
# pravděpodobnosti vyrobení vadného výrobku bude menší než 1 %.
# Předpokládáme nezávislé vady. „Menší než 1 %“ zde znamená odchylku menší než 0,01, tedy jeden
# procentní bod. Vedle normální aproximace uvedeme přesný binomický výpočet.

# a) Odhadněte odchylku podílu vad menší než 0,01 u 300 výrobků.
# Porovnáme normální aproximaci a přesný binomický výpočet pro ostré meze.
pravdepodobnost_vady <- 0.04
n <- 300
mez <- 0.01 / sqrt(pravdepodobnost_vady * (1 - pravdepodobnost_vady) / n)
pnorm(mez) - pnorm(-mez) # normální aproximace bez korekce
# Ostré meze: 9 < počet vad < 15, tedy 10 až 14.
pbinom(14, n, pravdepodobnost_vady) - pbinom(9, n, pravdepodobnost_vady)

# **b)**
# Jak se změní výsledek, jestliže zásilka bude obsahovat 3 000 výrobků?

# b) Zopakujte výpočet pro 3 000 výrobků.
# Změníme rozsah; přesný binomický výpočet zahrnuje počty 91 až 149.
n <- 3000
mez <- 0.01 / sqrt(pravdepodobnost_vady * (1 - pravdepodobnost_vady) / n)
pnorm(mez) - pnorm(-mez)
# Ostré meze: 90 < počet vad < 150, tedy 91 až 149.
pbinom(149, n, pravdepodobnost_vady) - pbinom(90, n, pravdepodobnost_vady)

# ### Příklad 3.
# Cestující pravidelně jezdí do zaměstnání a zpět MHD. Je známo, že doba čekání na příjezd MHD se
# pohybuje v mezích od 0 do 3 minut. Jaká je pravděpodobnost, že celková doba čekání zaměstnance na
# příjezd MHD během 23 pracovních dnů bude kratší než 80 minut?
# Předpokládáme 46 nezávislých čekání s rovnoměrným rozdělením na intervalu 0 až 3 minuty. Výsledek
# je normální aproximace.

# Y...doba i-tého čekání na MHD
# y ~ R(0; 3)
# X...celková doba čekání během 23 dnů (cesta tam a zpět ⇒ 46 čekání)
# X ~ N(46*stredni_hodnota; 46*rozptyl)
# P(X < 80)

a <- 0
b <- 3
n <- 46
stredni_hodnota <- (a + b) / 2
rozptyl <- (b - a)^2 / 12

pnorm(q = 80, mean = n * stredni_hodnota, sd = sqrt(n * rozptyl))

# ### Příklad 4.
# Předpokládejme, že průměrná spotřeba elektrické energie domácností v určitém městě v lednu je 120
# kWh a směrodatná odchylka spotřeby je 100 kWh. Určete pravděpodobnost, že průměrná spotřeba 100
# náhodně vybraných domácností bude větší než 140 kWh.
# Pro nezávislé domácnosti použijeme normální aproximaci průměru. Samotná střední hodnota a rozptyl
# neurčují přesnou pravděpodobnost.

# Xi...spotřeba i-té domácnosti
# X...průměrná spotřeba 100 domácností
# X ~ N(stredni_hodnota;Dxi/n)
# P(X > 140)

stredni_hodnota <- 120
rozptyl <- 100^2
n <- 100
1 - pnorm(q = 140, mean = stredni_hodnota, sd = sqrt(rozptyl / n))

# ### Příklad 5.
# Společnost Acme Battery Company vyvinula nový typ baterie mobilních telefonů. V průměru vydrží
# baterie 60 minut na jedno nabití. Směrodatná odchylka této doby je 4 minuty. Předpokládejme, že
# výrobní oddělení po 6 měsících spustí test kontroly kvality. Provedli dva náhodné výběry o rozsahu
# 10 baterií a v obou zjistili směrodatnou odchylku výdrže baterií větší než 6 minut. S jakou
# pravděpodobností takový výsledek mohli očekávat?
# Předpokládáme normální rozdělení výdrže a nezávislost obou výběrů i baterií uvnitř výběru.

# X = (n − 1)S^2/σ^2
# X ∼ χ_n-1
# P(S > 6) = P(X > ...)

n <- 10
pozorovana_odchylka <- 6
sigma <- 4
testova_statistika <- (n - 1) * pozorovana_odchylka^2 / sigma^2

pravdepodobnost_jednoho <- 1 - pchisq(q = testova_statistika, df = n - 1)
pravdepodobnost_jednoho
pravdepodobnost_jednoho^2

# ### Příklad 6.
# Z úmrtnostních tabulek vyplývá pravděpodobnost 0,99, že se 35letý muž dožije dalšího roku. Roční
# pojistné této věkové skupiny činí 2 000 Kč, v případě úmrtí pojišťovna vyplatí 100 000 Kč. Jaká je
# pravděpodobnost, že zisk z 500 pojištěných mužů ve věku 35 let bude alespoň 500 000 Kč?
#
# **a)** Řešte pomocí binomického rozdělení.
# Pravděpodobnost dožití bereme jako zadanou modelovou hodnotu a výsledky jednotlivých pojištění
# považujeme za nezávislé.

# a) Určete pravděpodobnost zisku alespoň 500 000 Kč přesně.
# Počet úmrtí je binomický; podmínka na zisk dovoluje nejvýše pět úmrtí.
# X...počet mužů z 500, kteří se nedožijí dalšího roku
# X ~ Bi(500; 0.01)
# Z = 500 · 2 000 − X · 100 000
# P(Z ≥ 500 000) = P(X ≤ 5)

pbinom(5, size = 500, prob = 0.01)

# **b)** Řešte pomocí aproximace binomického rozdělení rozdělením normálním.

# b) Aproximujte pravděpodobnost zisku normálním rozdělením.
# K hranici pěti úmrtí přidáme korekci na spojitost 0,5.
# X ~ Bi(500; 0.01) ~ N(500*0.01; 500*0.01*(1-0.01))
# P(X ≤ 5) ~ P(X < 5.5) (oprava na spojitost)

pnorm(5.5, mean = 500 * 0.01, sd = sqrt(500 * 0.01 * (1 - 0.01)))

# ### Příklad 7.
# Předpokládejme, že v populaci má přibližně 60 % mladých mužů vyšší než doporučenou hladinu
# cholesterolu v séru. S jakou pravděpodobností bude mít v náhodném výběru 200 mladých mužů více než
# 120 z nich vyšší než doporučenou hladinu cholesterolu v séru?
# Předpokládáme nezávislý výběr osob se stejnou zadanou pravděpodobností 0,6.

# **a)** Řešte pomocí binomického rozdělení.

# a) Určete přesně pravděpodobnost více než 120 zvýšených hladin.
# Počet je binomický; použijeme doplněk distribuční funkce v bodě 120.
# X...počet mladých mužů z 200 s vyšší než doporučenou hladinou cholesterolu v séru
# X ∼ Bi(200; 0.6)
# P(X > 120) = 1 - P(X ≤ 120)

1 - pbinom(120, size = 200, prob = 0.6)

# **b)** Řešte pomocí aproximace binomického rozdělení normálním rozdělením.

# b) Použijte normální aproximaci pro stejnou událost.
# Hranici pravého chvostu upravíme korekcí na spojitost na 120,5.
# X ~ N(200*0.6; 200*0.6(1-0.6)), tj. X ≈ N(120; 48)
# 1 - P(X ≤ 120) ~ 1 - P(X < 120.5) (oprava na spojitost)

1 - pnorm(120.5, mean = 200 * 0.6, sd = sqrt(200 * 0.6 * (1 - 0.6)))
