# Generováno z CV4/SNV.ipynb. Upravujte zdrojový notebook.


# # Cvičení 4 — Spojitá náhodná veličina
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková

# ## Hustota, distribuční funkce a integrace
#
# Pro veličinu s hustotou $f$ platí $f(x)\geq0$, $\int_{-\infty}^{\infty}f(x)\,dx=1$ a
# $$F(x)=P(X\leq x)=\int_{-\infty}^{x}f(t)\,dt.$$
# Pravděpodobnost intervalu je integrál hustoty nebo rozdíl distribuční funkce. Pravděpodobnost
# jediného bodu je nula, proto otevřenost krajů intervalu výsledek nemění.
#
# V R použijeme `integrate(f, lower, upper)`. Funkce `f` musí umět přijmout vektor; výsledek
# integrálu je v položce `$value`. Integrujeme pokud možno přímo přes nosič hustoty. Numerický
# výpočet doplňuje ruční odvození, které je hlavním cílem cvičení.

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

funkce <- function(x) x^2
integrate(funkce, lower = -1, upper = 2)$value

# ## Charakteristiky, podmínění a transformace
#
# Konstanty v distribuční funkci určíme z vlastností $F(-\infty)=0$, $F(\infty)=1$, neklesání a
# pravostranné spojitosti. Neznámou konstantu v hustotě určíme z normalizační podmínky $\int
# f(x)\,\mathrm{d}x=1$. Je-li distribuční funkce na části nosiče diferencovatelná, platí tam
# $f(x)=F'(x)$. Střední hodnotu a rozptyl získáme z momentů
# $$
# E(X)=\int_{-\infty}^{\infty}x f(x)\,\mathrm{d}x,\qquad
# D(X)=\int_{-\infty}^{\infty}x^2f(x)\,\mathrm{d}x-E(X)^2.
# $$
# Modus maximalizuje hustotu. Medián $m$ splňuje $F(m)=0{,}5$ a obecný $p$-kvantil je nejmenší
# hodnota $q_p$ s $F(q_p)\geq p$.
#
# Podmíněnou pravděpodobnost spojité veličiny počítáme stejně jako u jevů:
# $$
# P(X\in A\mid X\in B)=\frac{P(X\in A\cap B)}{P(X\in B)},\qquad P(X\in B)>0.
# $$
# Pro rostoucí transformaci $Y=aX+b$ s $a>0$ dosadíme inverzní vztah
# $$
# F_Y(y)=F_X\!\left(\frac{y-b}{a}\right),\qquad
# f_Y(y)=\frac1a f_X\!\left(\frac{y-b}{a}\right).
# $$
# Obecně u prosté diferencovatelné transformace použijeme absolutní hodnotu derivace inverzní
# funkce. Nosič transformujeme spolu s veličinou. Numerické `integrate()` používáme ke kontrole
# odvození a integrujeme přes skutečný nosič; funkce předaná integrátoru musí přijímat vektor
# vstupů.

# ### Označení funkcí v původních podkladech
#
# V původních řešeních se objevují lokální názvy `F.dist()` pro distribuční funkci a `f.dens()` pro
# hustotu; `FY.dist()` a `fY.dens()` se vztahují k transformované veličině Y. Nejde o balíčkové
# funkce R, ale o funkce definované autorem pro konkrétní příklad. Zde používáme české názvy a vždy
# uvádíme příslušnou definici; matematický vztah mezi hustotou, distribuční funkcí a transformací je
# stejný.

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
# | `integrate()` | `f`, `lower`, `upper` | Numericky integrujeme zadanou funkci pro pravděpodobnost
# či moment; výsledek čteme z `$value`. |
# | `exp()`, `log()` | `x` | Pracujeme s exponenciálou (`exp`) a přirozeným logaritmem (`log`) v
# hustotách a kvantilech. |
# | `ifelse()` | `test`, `yes`, `no` | Vyhodnotíme po prvcích podmínku, například jednotlivé větve
# distribuční funkce. |
# | `numeric()` | `length` | Vytvoříme číselný vektor nul jako základ pro doplnění hodnot funkce. |
# | `abline()` | `v`, `h`, `lty` | Doplníme referenční přímku, například hranici nebo regresní
# přímku. |
# | `lines()` | `x`, `…` | Přidáme spojnici do existujícího grafu, například křivku hustoty. |
# | `polygon()` | `x`, `y`, `col` | Vybarvíme oblast pod křivkou představující pravděpodobnost. |
# | `segments()` | `x0`, `y0`, `x1`, `y1`, `lwd` | Vykreslíme úsečky, například skoky a krajní
# hodnoty distribuční funkce. |
# | `funkce()` | `x` | Definujeme integrand pro úvodní ukázku numerické integrace. |
# | `hustota()`, `hustota_x()`, `hustota_y()`, `hustota_zivotnost()` | `x`, `y` | Vlastní funkce
# vrací hustotu příslušné veličiny včetně správného nosiče. |
# | `distribucni_funkce()`, `distribucni_funkce_y()`, `distribucni_x()`, `distribucni_y()`,
# `distribucni_zivotnost()` | `x`, `y` | Vlastní funkce vrací kumulativní pravděpodobnost a správně
# ošetřuje krajní intervaly. |
# | `x_fx()`, `y_fy()` | `x`, `y` | Vytvoříme integrand pro první moment, tedy hodnotu krát její
# hustotu. |
# | `xx_fx()`, `yy_fy()` | `x`, `y` | Vytvoříme integrand pro druhý moment; z něj a prvního momentu
# získáme rozptyl. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv4).
#
# ### 1. Životnost výrobku
#
# Spojitá životnost X v letech má pro $x>0$ distribuční funkci $F(x)=A+B e^{-x}$ a pro $x\leq0$ je
# nulová.
#
# - **a)** Určete A, B a nakreslete F.
#
# - **b)** Určete a nakreslete hustotu.
#
# - **c)** Určete $P(X\leq2)$ a vyznačte ji v obou grafech.
#
# - **d)** Totéž pro $P(1\leq X\leq4)$.
#
# - **e)** Určete $P(X>2\mid X>1)$.
#
# - **f)** Určete střední hodnotu a směrodatnou odchylku.
#
# - **g)** Určete hodnotu překročenou s pravděpodobností 0,75 a vyznačte ji.
#
# **Postup.** Z limity v nekonečnu dostáváme A = 1. Spojitost v nule dává A + B = 0, tedy B = −1.
# Derivováním dostaneme $f(x)=e^{-x}$ pro kladná x. V bodě
#
# - **g)** hledáme **25% kvantil**, nikoli 75% kvantil.

# a) Zadání: určete konstanty A, B a nakreslete distribuční funkci životnosti.
# Řešení: Limita v nekonečnu dává A = 1 a spojitost v nule B = -1.
A <- 1
B <- -1
distribucni_zivotnost <- function(x) ifelse(x < 0, 0, A + B * exp(-x))
x <- seq(0, 6, length.out = 300)
par(bg = "white")
plot(x, distribucni_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "F(x)")
c(A = A, B = B)

# b) Zadání: určete a nakreslete hustotu životnosti.
# Řešení: Na kladné poloose derivujeme distribuční funkci; mimo ni je hustota nulová.
hustota_zivotnost <- function(x) ifelse(x < 0, 0, exp(-x))
par(bg = "white")
plot(x, hustota_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "f(x)")

# c) Zadání: určete P(X <= 2) a vyznačte ji v obou grafech.
# Řešení: Pravděpodobnost je hodnota distribuční funkce v bodě 2; v hustotě vybarvíme integrální oblast.
pravdepodobnost_do_2 <- distribucni_zivotnost(2)
par(bg = "white")
plot(x, hustota_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "f(x)")
vybrana_x <- seq(0, 2, length.out = 100)
polygon(c(0, vybrana_x, 2), c(0, hustota_zivotnost(vybrana_x), 0), col = "grey85")
plot(x, distribucni_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "F(x)")
segments(0, distribucni_zivotnost(0), 0, pravdepodobnost_do_2, lwd = 2)
abline(v = c(0, 2), h = distribucni_zivotnost(c(0, 2)), lty = 2)
pravdepodobnost_do_2

# d) Zadání: určete P(1 <= X <= 4) a vyznačte ji v obou grafech.
# Řešení: Odečteme hodnoty distribuční funkce na koncích intervalu a vybarvíme odpovídající plochu.
pravdepodobnost_1_az_4 <- distribucni_zivotnost(4) - distribucni_zivotnost(1)
par(bg = "white")
plot(x, hustota_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "f(x)")
vybrana_x <- seq(1, 4, length.out = 100)
polygon(c(1, vybrana_x, 4), c(0, hustota_zivotnost(vybrana_x), 0), col = "grey85")
plot(x, distribucni_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "F(x)")
segments(1, distribucni_zivotnost(1), 1, distribucni_zivotnost(4), lwd = 2)
abline(v = c(1, 4), h = distribucni_zivotnost(c(1, 4)), lty = 2)
pravdepodobnost_1_az_4

# e) Zadání: určete P(X > 2 | X > 1).
# Řešení: Protože X > 2 implikuje X > 1, vydělíme dvě pravostranné pravděpodobnosti.
(1 - distribucni_zivotnost(2)) / (1 - distribucni_zivotnost(1))

# f) Zadání: určete střední hodnotu a směrodatnou odchylku.
# Řešení: Integrací prvních dvou momentů hustoty získáme rozptyl a jeho odmocninu.
stredni_zivotnost <- integrate(function(x) x * exp(-x), 0, Inf)$value
druhy_moment <- integrate(function(x) x^2 * exp(-x), 0, Inf)$value
c(
  stredni_hodnota = stredni_zivotnost,
  smerodatna_odchylka = sqrt(druhy_moment - stredni_zivotnost^2)
)

# g) Zadání: určete hodnotu překročenou s pravděpodobností 0,75 a vyznačte ji.
# Řešení: Hledáme 25% kvantil, protože pravděpodobnost napravo má být 0,75.
kvantil <- -log(0.75)
par(bg = "white")
plot(x, hustota_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "f(x)")
abline(v = kvantil, lty = 2)
plot(x, distribucni_zivotnost(x), type = "l", xlab = "Životnost [roky]", ylab = "F(x)")
abline(v = kvantil, h = 0.25, lty = 2)
kvantil

# Plocha pod hustotou na intervalu 0 až 2 odpovídá rozdílu hodnot distribuční funkce na jeho
# krajích.

# Plocha pod hustotou na intervalu 1 až 4 odpovídá rozdílu hodnot distribuční funkce na jeho
# krajích.

# ### 2. Hustota a transformace
#
# Hustota X je $f_X(x)=a/x$ pro $1<x\leq e$ a nula jinak.
#
# - **a)** Určete a a nakreslete hustotu.
#
# - **b)** Odvoďte a nakreslete F.
#
# - **c)** Pro $Y=2X-1$ určete obě funkce a nakreslete je.
#
# - **d)** Určete $P(0\leq Y<2)$ a vyznačte ji v grafech.
#
# **Postup.** Integrál $a\int_1^e dx/x=a$ musí být jedna. Proto a = 1 a $F_X(x)=\log x$ uvnitř
# nosiče. Monotónní transformace dává $F_Y(y)=F_X((y+1)/2)$ a $f_Y(y)=f_X((y+1)/2)/2$. Nosič Y je od
# 1 do $2e-1$.

# a) Zadání: určete normovací konstantu a a nakreslete hustotu X.
# Řešení: Integrál 1/x na intervalu (1,e] je jedna, proto a = 1.
a <- 1
hustota_x <- function(x) ifelse(x > 1 & x <= exp(1), a / x, 0)
x <- seq(0.5, 3.5, length.out = 300)
par(bg = "white")
plot(x, hustota_x(x), type = "l", xlab = "x", ylab = "f_X(x)")
a

# b) Zadání: odvoďte a nakreslete distribuční funkci X.
# Řešení: Uvnitř nosiče integrujeme 1/x od jedné do x, tedy získáme log(x).
distribucni_x <- function(x) {
  vysledek <- numeric(length(x))
  uvnitr <- x > 1 & x <= exp(1)
  vysledek[uvnitr] <- log(x[uvnitr])
  vysledek[x > exp(1)] <- 1
  vysledek
}
par(bg = "white")
plot(x, distribucni_x(x), type = "l", xlab = "x", ylab = "F_X(x)")

# c) Zadání: pro Y = 2X - 1 určete hustotu i distribuční funkci a nakreslete je.
# Řešení: Dosadíme inverzní transformaci (y+1)/2 a hustotu vydělíme absolutní derivací 2.
hustota_y <- function(y) hustota_x((y + 1) / 2) / 2
distribucni_y <- function(y) distribucni_x((y + 1) / 2)
y <- seq(0, 5, length.out = 300)
par(bg = "white")
plot(y, hustota_y(y), type = "l", xlab = "y", ylab = "f_Y(y)")
plot(y, distribucni_y(y), type = "l", xlab = "y", ylab = "F_Y(y)")

# d) Zadání: určete P(0 <= Y < 2) a vyznačte ji v grafech.
# Řešení: Spojité rozdělení dovoluje odečíst F_Y(0) od F_Y(2); v hustotě vyznačíme skutečný průnik s nosičem.
pravdepodobnost <- distribucni_y(2) - distribucni_y(0)
par(bg = "white")
plot(y, hustota_y(y), type = "l", xlab = "y", ylab = "f_Y(y)")
vybrana_y <- seq(1, 2, length.out = 100)
polygon(c(1, vybrana_y, 2), c(0, 1 / (vybrana_y + 1), 0), col = "grey85")
plot(y, distribucni_y(y), type = "l", xlab = "y", ylab = "F_Y(y)")
abline(v = 2, h = distribucni_y(2), lty = 2)
pravdepodobnost

# ## Původní ze sbírky
# ### Příklad 1.
# Náhodná veličina X má distribuční funkci
#
# $F(x)=\begin{cases}
# 0    &      x \leq 0 \\
# cx^2 &  0 < x \leq 1 \\
# 1    &  1 < x
# \end{cases}$
#
# Jaké hodnoty může nabývat konstanta c?

konstanta <- 1
# Spojitost v x = 1 vyžaduje c * 1^2 = 1.
konstanta

# ### Příklad 2.
# Rozdělení náhodné veličiny X je dáno hustotou
#
# $f(x)=\begin{cases}
# 2x+2 & x \in <-1;0> \\
# 0    & x \notin <-1;0>
# \end{cases}$
#
# Určete:
#
# **2. a)**
# $F(x)$,

# a) Zadání: určete distribuční funkci X.
# Řešení: Integrujeme hustotu po částech a výslednou funkci vykreslíme.
distribucni_funkce <- function(x) {
  ifelse(x < -1, 0, ifelse(x <= 0, (x + 1)^2, 1))
}
x <- seq(from = -2, to = 1, by = 0.01) # body na ose x
distribucni_hodnoty <- distribucni_funkce(x) # hodnoty f(x)
plot(x, distribucni_hodnoty, type = "l") # vykreslit tečky (cex je velikost)

# **2. b)**
# $P(−2 ≤ X ≤ −0.5), P(−2 ≤ X ≤ −1), P(X > 0.5), P(X = 0.3)$

# b) Zadání: určete čtyři zadané pravděpodobnosti.
# Řešení: Integrujeme hustotu přes průnik intervalů s nosičem; bodová pravděpodobnost spojité veličiny je nula.
hustota <- function(x) {
  ifelse(x >= -1 & x <= 0, 2 * x + 2, 0)
}
# P(−2 ≤ X ≤ −0.5)
integrate(hustota, -2, -0.5)$value
integrate(hustota, -1, -0.5)$value
# P(−2 ≤ X ≤ −1)
integrate(hustota, -2, -1)$value
1 - distribucni_funkce(0.5) # mimo nosič, tedy nula
# P(X = 0.3)
integrate(hustota, 0.3, 0.3)$value
# je jasné že tato pravděpodobnost je 0
# odpovídá integrálu s a=b tedy s nulovou velikostí na ose x

# **2. c)**
# střední hodnotu, rozptyl a směrodatnou odchylku náhodné veličiny X.

# c) Zadání: určete střední hodnotu, rozptyl a směrodatnou odchylku.
# Řešení: První dva momenty získáme integrací a rozptyl jako E(X^2)-E(X)^2.
# E(X)
x_fx <- function(x) {
  fx <- hustota(x)
  return(x * fx)
}
# integrujeme jen tam kde víme, že je f(x) nenulová
stredni_hodnota_x <- integrate(x_fx, -1, 0)$value
stredni_hodnota_x
# E(X^2)
xx_fx <- function(x) {
  fx <- hustota(x)
  return(x * x * fx)
}
# integrujeme jen tam kde víme, že je f(x) nenulová
druhy_moment_x <- integrate(xx_fx, -1, 0)$value
druhy_moment_x
# D(X)
rozptyl_x <- druhy_moment_x - stredni_hodnota_x^2
rozptyl_x
# sigma(x)
odchylka_x <- sqrt(rozptyl_x)
odchylka_x

# **2. d)**
# modus $\hat{x}$

# d) Zadání: určete modus X.
# Řešení: Rostoucí hustota nabývá maxima na pravém konci nosiče.
modus <- 0 # hustota je na [-1, 0] rostoucí
modus

# **2. e)**
# medián $x_{0,5}$

# e) Zadání: určete medián X.
# Řešení: Vyřešíme rovnici F(x)=0,5 a výsledek vyznačíme v grafu.
median <- sqrt(0.5) - 1
median
x <- seq(-1.5, 0.5, length.out = 200)
plot(x, distribucni_funkce(x), type = "l", xlab = "x", ylab = "F(x)")
abline(h = 0.5, v = median, lty = 2)

# ### Příklad 3.
# Náhodná veličina $Y$ je definována jako: $Y = 3X+1$, kde $X$ je náhodná veličina z předcházejícího
# příkladu. Určete:
#
#
# **3. a)**
# $F_Y(y)$

# a) Zadání: určete distribuční funkci Y = 3X + 1.
# Řešení: Rostoucí transformaci invertujeme a dosadíme do F_X.
distribucni_funkce_y <- function(y) distribucni_funkce((y - 1) / 3)
y <- seq(-3, 2, length.out = 200)
plot(y, distribucni_funkce_y(y), type = "l", xlab = "y", ylab = "F_Y(y)")

# **3. b)**
# $f_Y(y)$

# b) Zadání: určete hustotu Y.
# Řešení: Do hustoty X dosadíme inverzní transformaci a vydělíme derivací 3.
hustota_y <- function(y) hustota((y - 1) / 3) / 3
integrate(hustota_y, -2, 1)$value
plot(y, hustota_y(y), type = "l", xlab = "y", ylab = "f_Y(y)")

# **3. c)**
# $E(Y), D(Y), \sigma(Y)$

# c) Zadání: určete E(Y), D(Y) a směrodatnou odchylku.
# Řešení: Momentové integrály ověříme lineárními transformačními vztahy.
# E(Y)
y_fy <- function(y) {
  fy <- hustota_y(y)
  return(y * fy)
}
# integrujeme jen tam kde víme, že je f(y) nenulová
stredni_hodnota_y <- integrate(y_fy, -2, 1)$value
stredni_hodnota_y
0
# alternativně
stredni_hodnota_y <- 3 * stredni_hodnota_x + 1
stredni_hodnota_y
# E(Y^2)
yy_fy <- function(y) {
  fy <- hustota_y(y)
  return(y * y * fy)
}
# integrujeme jen tam kde víme, že je f(y) nenulová
druhy_moment_y <- integrate(yy_fy, -2, 1)$value
druhy_moment_y
1 / 2
# D(Y)
rozptyl_y <- druhy_moment_y - stredni_hodnota_y^2
rozptyl_y
1 / 2
# alternativně
rozptyl_y <- 3^2 * rozptyl_x
rozptyl_y
# sigma(Y)
sqrt(rozptyl_y)
sqrt(2) / 2

# ### Příklad 4.
# Spočtěte $\omega$ takové, aby náhodná veličina $X$ s hustotou pravděpodobnosti:
#
# $f(x)=\begin{cases}
# 0 & x < 0 \\
# 3e^{-3x}    & x \geq 0
# \end{cases}$
#
# byla s pravděpodobností 0.3 větší než $\omega$

distribucni_funkce <- function(x) {
  res <- 1 - exp(-3 * x)
  res[x < 0] <- 0 # 0 pro x<=0
  return(res)
}

x <- seq(from = -1, to = 3, by = 0.001) # body na ose x
distribucni_hodnoty <- distribucni_funkce(x)
plot(x, distribucni_hodnoty, type = "l")
lines(c(-1, 3), c(0.7, 0.7))

x[distribucni_hodnoty >= 0.7][1]

-1 / 3 * log(0.3)
