# Generováno z CV5/vybrana_rozd_SNV.ipynb. Upravujte zdrojový notebook.


# # Cvičení 5 — Vybraná rozdělení spojité náhodné veličiny
#
# Martina Litschmannová, Adéla Vrtková, Michal Béreš

# ## Funkce pro práci s rozdělením
#
# | Prefix | Význam | Příklad |
# | --- | --- | --- |
# | `d` | Hustota $f(x)$, nikoli pravděpodobnost bodu | `dnorm(x, mean, sd)` |
# | `p` | Distribuční funkce $P(X\leq x)$ | `pnorm(x, mean, sd)` |
# | `q` | Kvantil: nejmenší $x$ s $F(x)\geq p$ | `qnorm(p, mean, sd)` |
# | `r` | Náhodný výběr | `rnorm(n, mean, sd)` |
#
# U rozdělení s hustotou je pravděpodobnost jednoho bodu nulová. Proto $P(X\leq x)=P(X<x)$. Pro
# pravý ocas lze použít `lower.tail = FALSE`. Parametr `sd` znamená směrodatnou odchylku, nikoli
# rozptyl.

# ## Přehled rozdělení
# ### Rovnoměrné rozdělení: $$X \sim Ro(a, b)$$
# - náhodná veličina nabývá pouze hodnot větších než $a$ a menších než $b$
# - všechny hodnoty mají stejnou hustotu výskytu -> hustota pravděpodobnosti je konstantní mezi $a$
# a $b$, jinde nulová
#
# $$f(x) = \begin{cases} \frac{1}{b-a} & \text{pro } x \in (a, b) \\ 0 & \text{jinak} \end{cases}$$
# $$F(x) = \begin{cases} 0 & \text{pro } x \leq a \\ \frac{x-a}{b-a} & \text{pro } x \in (a, b) \\ 1
# & \text{pro } x \geq b \end{cases}$$
# $$E(X) = \frac{a+b}{2}$$
# $$D(X) = \frac{(b-a)^2}{12}$$

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

# Hustota pravděpodobnosti f(x)
a <- 2 # odkud
b <- 4 # kam
x <- 3
dunif(x, a, b)

# Distribuční funkce F(x) = P(X < x)
punif(x, a, b)

# vykreslíme si Hustotu pravděpodobnosti
x <- seq(from = 0, to = 6, by = 0.01)
f_x <- dunif(x, a, b)
plot(x, f_x, cex = 0.1) # cex je velikost markerů
grid()

# vykreslíme si Distribuční funkci
distribucni_hodnoty <- punif(x, a, b)
plot(x, distribucni_hodnoty, type = "l")
grid()

# kvantilová funkce F^(-1)(p) = x: P(X<x)=p
a <- 2 # odkud
b <- 4 # kam
p <- 0.75
qunif(p, a, b)

# ### Exponenciální rozdělení: $$X \sim Exp(\lambda)$$
# - doba do události v homogenním Poissonově procesu se stálou intenzitou
# - parametr $\lambda$ je tentýž co v Poissonově rozdělení
# - střední hodnota je: $E(X)=1 / \lambda$
#
# $$f(x) = \begin{cases} \lambda e^{-\lambda x} & \text{pro } x \geq 0 \\ 0 & \text{jinak}
# \end{cases}$$
# $$F(x) = \begin{cases} 1 - e^{-\lambda x} & \text{pro } x \geq 0 \\ 0 & \text{jinak} \end{cases}$$
# $$E(X) = \frac{1}{\lambda}$$
# $$D(X) = \frac{1}{\lambda^2}$$

# Hustota pravděpodobnosti f(x)
lambda <- 2
x <- 1
dexp(x, lambda)

# Distribuční funkce F(x) = P(X < x)
pexp(x, lambda)

# vykreslíme si Hustotu pravděpodobnosti
x <- seq(from = -1, to = 6, by = 0.001)
f_x <- dexp(x, lambda)
plot(x, f_x, cex = 0.1)
grid()

# vykreslíme si Distribuční funkci
distribucni_hodnoty <- pexp(x, lambda)
plot(x, distribucni_hodnoty, type = "l")
grid()

# kvantilová funkce F^(-1)(p) = x: P(X<x)=p
lambda <- 2
p <- 0.5
qexp(p, a, b)

# ### Weibullovo rozdělení
#
# Použijeme parametr měřítka $\theta>0$ (`scale`) a tvaru $\beta>0$ (`shape`). Pro $x\geq0$ je
# $$F(x)=1-\exp\!\left[-(x/\theta)^\beta\right].$$
# Intenzita poruch je klesající pro $\beta<1$, konstantní pro $\beta=1$ a rostoucí pro $\beta>1$.
# Dvouparametrický Weibullův model nepopisuje libovolný průběh intenzity. Exponenciální rozdělení
# odpovídá $\beta=1$ a $\theta=1/\lambda$.

# Hustota pravděpodobnosti f(x)
theta <- 3 # ekvivalent 1/lambda u exp. rozdělení
beta <- 2 # beta = 1 -> exponenciální rozdělení
x <- 5
dweibull(x, shape = beta, scale = theta)

# Distribuční funkce F(x) = P(X < x)
pweibull(x, shape = beta, scale = theta)

# vykreslíme si Hustotu pravděpodobnosti
x <- seq(from = -1, to = 10, by = 0.001)
f_x <- dweibull(x, shape = beta, scale = theta)
plot(x, f_x, cex = 0.1)
grid()

# vykreslíme si Distribuční funkci
distribucni_hodnoty <- pweibull(x, shape = beta, scale = theta)
plot(x, distribucni_hodnoty, type = "l")
grid()

# ### Normální rozdělení: $$X \sim N(\mu,\sigma^2)$$
# - rozdělení modelující např. chyby měření, chování součtu/průměru mnoha jiných náhodných veličin
# - viz. Centrální limitní věta
# - $\mu$ je přímo střední hodnota rozdělení: $$E(X)=\mu$$
# - $\sigma$ je přímo směrodatná odchylka rozdělení: $$D(X)=\sigma^2$$
# - s parametry $\mu=0,\sigma=1$ se nazývá normované normální rozdělení
#
# $$f(x) = \frac{1}{\sqrt{2\pi}\sigma} e^{-\frac{(x-\mu)^2}{2\sigma^2}}$$
# Normální model součtu či průměru je přesný pro nezávislé normální veličiny; centrální limitní věta
# dává za dalších předpokladů aproximaci, nikoli univerzální přesný model.

# Hustota pravděpodobnosti f(x)
mu <- 2
sigma <- 3
x <- 4
dnorm(x, mean = mu, sd = sigma)

# Distribuční funkce F(x) = P(X < x)
pnorm(x, mean = mu, sd = sigma)

# vykreslíme si Hustotu pravděpodobnosti
x <- seq(from = -10, to = 15, by = 0.01)
f_x <- dnorm(x, mean = mu, sd = sigma)
plot(x, f_x, type = "l")
grid()

# vykreslíme si Distribuční funkci
distribucni_hodnoty <- pnorm(x, mean = mu, sd = sigma)
plot(x, distribucni_hodnoty, type = "l")
grid()

# kvantilová funkce F^(-1)(p) = x: P(X<x)=p
mu <- 2
sigma <- 3
p <- 0.5
qnorm(p, mean = mu, sd = sigma)

# ## Doplňující úlohy
#
# Původ podkladů a jejich zapracování: [mapa zdrojů](../docs/source-map.md).
#
# Zdroj: `ps_doplnkove_priklady_rozdeleni_SNV_ML` (PDF/DOCX), příklady 1–5, a `skript_6`. Zadané
# parametry představují početní modely. Samostatná podotázka 5d je již v původním příkladu 4 níže.

# ### 1. Vláček v zoo
#
# Vláček vyjíždí každých 30 minut.
#
# - **a)** Při rovnoměrném náhodném příchodu určete rozdělení čekací doby, hustotu a distribuční
# funkci a nakreslete je.
#
# - **b)** Určete pravděpodobnost čekání delšího než pět minut a vyznačte ji v grafech.
#
# **Postup řešení.** Doba čekání má rovnoměrné rozdělení na intervalu 0 až 30 minut; pravděpodobnost
# je poměr délek 25/30.

x <- seq(-2, 32, length.out = 400)
plot(x, dunif(x, 0, 30), type = "l", xlab = "Čekání [min]", ylab = "f(x)")
polygon(c(5, 5, 30, 30), c(0, 1 / 30, 1 / 30, 0), col = "grey85")
plot(x, punif(x, 0, 30), type = "l", xlab = "Čekání [min]", ylab = "F(x)")
segments(5, punif(5, 0, 30), 5, 1, lwd = 2)
punif(5, 0, 30, lower.tail = FALSE)

# ### 2. Délka těhotenství
#
# V zadaném normálním modelu má délka těhotenství střední hodnotu 266 dní a směrodatnou odchylku 16
# dní.
#
# - **a)** Nakreslete hustotu.
#
# - **b)** Určete procento délek nejvýše 246 dní.
#
# - **c)** Určete procento v intervalu 250–282 dní a vyznačte je.
#
# - **d)** Určete délku překročenou pouze u 10 % a vyznačte ji.
#
# - **e)** Určete a interpretujte dolní a horní kvartil.
#
# **Postup řešení.** Procenta získáme vynásobením pravděpodobností stem. 90% kvantil překročí
# desetina modelové populace, pod dolním a horním kvartilem leží 25 % a 75 % délek.

x <- seq(210, 325, length.out = 400)
plot(x, dnorm(x, 266, 16), type = "l", xlab = "Délka [dny]", ylab = "f(x)")
vybrana_x <- seq(250, 282, length.out = 100)
polygon(c(250, vybrana_x, 282), c(0, dnorm(vybrana_x, 266, 16), 0), col = "grey85")
kvantil_90 <- qnorm(0.9, 266, 16)
abline(v = kvantil_90, lty = 2)
100 * pnorm(246, 266, 16)
100 * (pnorm(282, 266, 16) - pnorm(250, 266, 16))
kvantil_90
qnorm(c(0.25, 0.75), 266, 16)

# ### 3. Délka remise
#
# Délka bezpříznakového období je v úloze modelována exponenciálním rozdělením se střední hodnotou
# jeden rok, čas měříme v měsících.
#
# - **a)** Nakreslete hustotu a distribuční funkci.
#
# - **b)** Určete a interpretujte medián.
#
# - **c)** Porovnejte jej se střední hodnotou.
#
# - **d)** Jakou dobu překročí pouze 10 %?
#
# - **e)** Určete pravděpodobnost alespoň dvou let a vyznačte ji v grafech.
#
# **Postup řešení.** Intenzita je 1/12 za měsíc. Medián rozděluje modelové doby na dvě poloviny a je
# menší než průměr: exponenciální rozdělení má dlouhý pravý ocas.

intenzita <- 1 / 12
x <- seq(0, 72, length.out = 400)
plot(x, dexp(x, intenzita), type = "l", xlab = "Doba [měsíce]", ylab = "f(x)")
vybrana_x <- seq(24, 72, length.out = 200)
polygon(c(24, vybrana_x, 72), c(0, dexp(vybrana_x, intenzita), 0), col = "grey85")
# Ocas pokračuje i za pravý okraj grafu.
plot(x, pexp(x, intenzita), type = "l", xlab = "Doba [měsíce]", ylab = "F(x)")
segments(24, pexp(24, intenzita), 24, 1, lwd = 2)
c(prumer = 12, median = qexp(0.5, intenzita), kvantil_90 = qexp(0.9, intenzita))
pexp(24, intenzita, lower.tail = FALSE)

# ### 4. Rychlost větru
#
# Rychlost větru má Weibullovo rozdělení s parametrem tvaru 2 a měřítka 7 m/s.
#
# - **a)** Nakreslete hustotu a distribuční funkci.
#
# - **b)** Určete pravděpodobnost překročení 9 m/s a vyznačte ji.
#
# - **c)** Určete pravděpodobnost intervalu 8,0–10,7 m/s (zadaný 5. stupeň).
#
# - **d)** Při informaci, že rychlost leží mezi 10,8 a 13,8 m/s, určete pravděpodobnost překročení
# 12,0 m/s.
#
# **Postup řešení.** V posledním bodě počítáme podmíněnou pravděpodobnost; čitatel odpovídá
# intervalu 12,0–13,8 a jmenovatel 10,8–13,8.

x <- seq(0, 25, length.out = 400)
plot(x, dweibull(x, shape = 2, scale = 7), type = "l", xlab = "Rychlost [m/s]", ylab = "f(x)")
vybrana_x <- seq(9, 25, length.out = 200)
polygon(c(9, vybrana_x, 25), c(0, dweibull(vybrana_x, 2, 7), 0), col = "grey85")
plot(x, pweibull(x, 2, 7), type = "l", xlab = "Rychlost [m/s]", ylab = "F(x)")
segments(9, pweibull(9, 2, 7), 9, 1, lwd = 2)
pweibull(9, 2, 7, lower.tail = FALSE)
pweibull(10.7, 2, 7) - pweibull(8, 2, 7)
(pweibull(13.8, 2, 7) - pweibull(12, 2, 7)) /
  (pweibull(13.8, 2, 7) - pweibull(10.8, 2, 7))

# ### 5. Doplnění úlohy o chybě měření
#
# Chyba měření X má normální rozdělení se střední hodnotou 0 a směrodatnou odchylkou 3 mm.
#
# - **a)** Nakreslete hustotu.
#
# - **b)** Určete $P(0<X<2{,}4)$.
#
# - **c)** Určete velikost chyby nepřekročenou s pravděpodobností 80 % a vyznačte ji.
#
# - **e)** Kolik je pravděpodobnost, že do prvního zjištění chyby větší než 3 mm potřebujeme alespoň
# pět nezávislých měření? Podotázka
#
# - **d)** o třech měřeních je vyřešena v původním příkladu 4.
#
# **Postup řešení.** „Velikost chyby“ v bodě
#
# - **c)** chápeme jako absolutní hodnotu: hledáme $P(|X|\leq a)=0{,}8$, tedy 90% kvantil X. Pro
# srovnání uvedeme také 80% kvantil podepsané chyby. V bodě
#
# - **e)** „větší než 3 mm“ znamená $X>3$; prvních čtyři měření musí být neúspěšná.

x <- seq(-12, 12, length.out = 400)
mez_absolutni <- qnorm(0.9, mean = 0, sd = 3)
plot(x, dnorm(x, 0, 3), type = "l", xlab = "Chyba [mm]", ylab = "f(x)")
abline(v = c(-mez_absolutni, mez_absolutni), lty = 2)
pnorm(2.4, 0, 3) - pnorm(0, 0, 3)
mez_absolutni
qnorm(0.8, 0, 3) # kvantil podepsané chyby
pravdepodobnost_uspechu <- pnorm(3, 0, 3, lower.tail = FALSE)
(1 - pravdepodobnost_uspechu)^4

# ## Původní ze sbírky

# ### Příklad 1.
# Výška v populaci chlapců ve věku 3,5-4 roky má normální rozdělení se střední hodnotou 102 cm a
# směrodatnou odchylkou 4,5 cm. Určete, jaké procento chlapců v uvedeném věku má výšku menší nebo
# rovnou 93 cm.
# Parametry bereme jako zadaný model této početní úlohy.

# X ... výška chlapců ve věku 3.5 až 4 roky (cm)
# X ~ N(mu = 102, sd = 4.5)

mu <- 102
sigma <- 4.5

# P(X<=93)=F(93)
pnorm(93, mean = mu, sd = sigma)

# ### Příklad 2.
# Průměrná životnost strojní součástky je 30 000 hodin. Předpokládejme, že součástka je v období
# stabilního života. Určete:
# Stabilní život zde modelujeme konstantní intenzitou poruch, tedy exponenciálním rozdělením.

# X ... životnost součástky (h)
# X ~ Exp(lambda), kde E(X)=1/lambda

lambda <- 1 / 30000

# **a)**
# pravděpodobnost, že součástka nevydrží více než 2 000 hodin,

# a) P(X<2000)=F(2000)
pexp(2000, lambda)

# **b)**
# pravděpodobnost, že součástka vydrží více než 35 000 hodin,

# b) P(X>35000)=1-F(35000)
1 - pexp(35000, lambda)

# **c)**
#  dobu, do níž se porouchá 95 % součástek.

# c) P(X<t)=0,95 -> F(t)=0,95 -> t… 95% kvantil
qexp(0.95, lambda)

# ### Příklad 3.
# Výrobní zařízení má poruchu v průměru jednou za 2000 hodin. Veličina Y představující dobu čekání
# na poruchu má exponenciální rozdělení. Určete dobu T0 tak, aby pravděpodobnost, že přístroj bude
# pracovat delší dobu než T0, byla 0,99.

# X ... doba čekání na poruchu (h)
# X ~ Exp(lambda), kde E(X)=1/lambda
lambda <- 1 / 2000

# P(X>t)=0,99 -> 1-F(t)=0,99 -> F(t)=0,01 -> t… 1% kvant.
qexp(0.01, lambda)

# ### Příklad 4.
# Výsledky měření jsou zatíženy jen normálně rozdělenou chybou s nulovou střední hodnotou a se
# směrodatnou odchylkou 3 mm. Jaká je pravděpodobnost, že při 3 měřeních bude alespoň jednou chyba v
# intervalu (0 mm; 2,4 mm)?
# Předpokládáme nezávislé chyby jednotlivých měření. Tato úloha odpovídá podotázce 5d v nových
# podkladech a není tam opakována.

# Y… velikost chyby měření (mm)
# Y ~ N(mu = 0,sigma = 3)

mu <- 0
sigma <- 3

# pravdepodobnost_intervalu… pravd., že chyba měření bude v int. 0,0-2,4 mm
pravdepodobnost_intervalu <- pnorm(2.4, mean = mu, sd = sigma) - pnorm(0, mean = mu, sd = sigma)
pravdepodobnost_intervalu

# X … počet chyb měření v int. 0 mm -2,4 mm ve 3 měř.
# X ~ Bi(n = 3,p = pravdepodobnost_intervalu)
n <- 3
p <- pravdepodobnost_intervalu

# P(X>=1)=1-P(X=0)
1 - dbinom(0, n, p)

# ### Příklad 5.
# Ve velké počítačové síti se průměrně přihlašuje 25 uživatelů za hodinu. Určete pravděpodobnost,
# že:
#
#
# **a)** se nikdo nepřihlásí během 14:30 - 14:36,
# Předpokládáme homogenní Poissonův proces přihlášení.

# X … počet uživatelů přihlášených za 6 minut
# X ~ Po(lt = 2.5)

lambda <- 25 / 60
t <- 6
lt <- lambda * t

# P(X=0)
dpois(0, lt)

# **b)**
# do dalšího přihlášení uběhnou 2-3 minuty.

# Y … doba do dalšího přihlášení
# Y ~ Exp(lambda = 25/60), kde E(X)=1/lambda
lambda <- 25 / 60

# P(2<Y<3)=F(3)-F(2)
pexp(3, lambda) - pexp(2, lambda)

# **c)**
# Určete maximální délku časového intervalu tak, aby pravděpodobnost, že se nikdo nepřihlásí byla
# alespoň 0,90.

# P(Y>t)=0,90 -> 1-F(t)=0,90 -> F(t)=0,10 -> t…10% kv.

qexp(0.10, lambda) * 60

# ### Příklad 6.
# Náhodná veličina X má normální rozdělení $N(\mu; \sigma^2)$. Určete:
#
#
# **a)**
# $P(\mu − 2\sigma < X < \mu + 2\sigma)$,

# P(µ − 2σ < X < µ + 2σ) = F_X(µ + 2σ) - F_X(µ - 2σ)
# Z = (X - µ)/σ ~N(0,1)
# P(µ − 2σ < X < µ + 2σ) = P(-2 < Z < 2) = F_Z(2) - F_Z(-2)

pnorm(2, mean = 0, sd = 1) - pnorm(-2, mean = 0, sd = 1)

# **b)**
# nejmenší $k \in  \mathbb{Z}$, tak, aby $P(\mu − k\sigma < X < \mu + k\sigma) > 0.99$.

# normální rozdělení je symetrické
# P(µ − kσ < X < µ + kσ) = P(-k < Z < k) = F_Z(k) - F_Z(-k) = 2F_Z(k) - 1 = 0.99
# F_Z(k) = 0.995

k <- qnorm(0.995, mean = 0, sd = 1)
k

for (k in 1:5) {
  p <- pnorm(k, mean = 0, sd = 1) - pnorm(-k, mean = 0, sd = 1)
  print(paste0(k, ":", p))
}

# ### Příklad 7.
# Na prohlídce výstavy je promítán doprovodný film o životě autora vystavovaných děl. Jeho projekce
# začíná každých 20 minut. Určete pravděpodobnost, že pokud náhodně přijdete do promítacího sálu,
# Předpokládáme rovnoměrný příchod vzhledem k dvacetiminutovému intervalu.

# Y … doba do začátku další projekce
# Y ~ Ro(a=0, b=20)

a <- 0
b <- 20

# **a)**
# nebudete na začátek filmu čekat víc než 5 minut,

# P(X<5)
punif(5, a, b)

# **b)**
# budete čekat mezi 5 a 10 minutami,

# P(5<X<10)
punif(10, a, b) - punif(5, a, b)

# **c)**
# střední hodnotu a směrodatnou odchylku doby čekání na začátek filmu.

stredni_hodnota <- (a + b) / 2
stredni_hodnota

rozptyl <- (a - b)^2 / 12
rozptyl

smerodatna_odchylka <- sqrt(rozptyl)
smerodatna_odchylka

# ### Příklad 8.
# Při kontrole jakosti přebíráme součástku pouze tehdy, jestliže se její rozměr pohybuje v mezích
# 26-27 mm. Rozměry součástek mají normální rozdělení se střední hodnotou 26,4 mm a směrodatnou
# odchylkou 0,2 mm. Jaká je pravděpodobnost, že rozměr součástky náhodně vybrané ke kontrole bude v
# požadovaných mezích?

# X ... rozměr součástky (mm)
# X ~ N(mu =  26.4,sigma = 0.2)

mu <- 26.4
sigma <- 0.2

# P(26<X<27)=F(27)-F(26)
pnorm(27, mean = mu, sd = sigma) - pnorm(26, mean = mu, sd = sigma)

# ### Příklad 9.
# Délka skoků sportovce Jakuba měřená v cm má normální rozdělení $N(\mu_1; \sigma_1^2)$, kde $\mu_1
# = 690$ a $\sigma_1 = 10$. Délka skoků sportovce Aleše měřená v cm má také normální rozdělení
# $N(\mu_2; \sigma_2^2)$, kde $\mu_2 = 705$ a $\sigma_2 = 15$. Na závody se kvalifikuje ten, kdo ze
# dvou skoků alespoň jednou skočí více než 700 cm.
#
# **a)** S jakou pravděpodobností bude skok Jakuba (a Aleše) kvalifikační?
# Předpokládáme nezávislost jednotlivých skoků i obou sportovců.

# SJ ... délka skoku Jakuba
# SJ ~ N(mu = 690,sigma = 10)
prumer_jakub <- 690
odchylka_jakub <- 10

# SA … délka skoku Aleše
# SA ~ N(mu = 705,sigma = 15)
prumer_ales <- 705
odchylka_ales <- 15

# J...Jakubův skok je úspěšný (delší než 700 cm)
# A...Alešův skok je úspěšný (delší než 700 cm)

# P(J)=P(SJ>700)=1-F(700)
pravdepodobnost_jakub <- 1 - pnorm(700, mean = prumer_jakub, sd = odchylka_jakub)
pravdepodobnost_jakub

# P(A)=P(SA>700)=1-F(700)
pravdepodobnost_ales <- 1 - pnorm(700, mean = prumer_ales, sd = odchylka_ales)
pravdepodobnost_ales

# **b)** S jakou pravděpodobností se kvalifikuje Jakub (a Aleš)?

# KJ … Jakub se kvalifikuje na závody,
# P(KJ) = 1-(1-P(J))(1-P(J))
kvalifikace_jakub <- 1 - (1 - pravdepodobnost_jakub) * (1 - pravdepodobnost_jakub)
kvalifikace_jakub

# KA … Aleš se kvalifikuje na závody,
# P(KA) = 1-(1-P(A))(1-P(A))
kvalifikace_ales <- 1 - (1 - pravdepodobnost_ales) * (1 - pravdepodobnost_ales)
kvalifikace_ales

# **c)**
# S jakou pravděpodobností se oba dva kvalifikují na závody?

kvalifikace_jakub * kvalifikace_ales

# **d)**
# S jakou pravděpodobností se kvalifikuje Aleš, ale Jakub ne?

(1 - kvalifikace_jakub) * kvalifikace_ales
