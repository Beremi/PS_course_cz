# Generováno z CV2/DNV.ipynb. Upravujte zdrojový notebook.


# # Cvičení 2 — Diskrétní náhodná veličina
#
# Michal Béreš, Adéla Vrtková, Martina Litschmannová
#
# ## Základní pojmy
#
# Náhodná veličina $X$ přiřazuje výsledkům pokusu reálná čísla (formálně jde o měřitelnou funkci).
# Diskrétní veličina nabývá konečně nebo spočetně mnoha hodnot $x_i$. Pravděpodobnostní funkce je
# $p(x_i)=P(X=x_i)$, kde $p(x_i)\geq0$ a $\sum_i p(x_i)=1$.
#
# V celém kurzu používáme **pravostrannou distribuční funkci**
# $$F(x)=P(X\leq x)=\sum_{x_i\leq x}p(x_i).$$
# Některé původní podklady používají $P(X<x)$. Při přepisu proto měníme otevřenost intervalů, nikoli
# polohu skoků ani pravděpodobnosti jednotlivých hodnot.
#
# Střední hodnota a rozptyl jsou
# $$E(X)=\sum_i x_i p(x_i),\qquad D(X)=E(X^2)-E(X)^2.$$
# Směrodatná odchylka je $\sqrt{D(X)}$. Pro funkci $g$ platí $E(g(X))=\sum_i g(x_i)p(x_i)$, pokud
# příslušný moment existuje. Modus je každá hodnota s maximální pravděpodobností; modů může být
# více.
#
# ## Jednoduché grafy
#
# Pro sloupcový graf stačí `plot(..., type = "h")`. Distribuční funkci konečného rozdělení
# vykreslíme pomocí `stepfun()`; vstupní hodnoty musí být seřazené a nesmějí se opakovat.

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

graf_pravdepodobnosti <- function(hodnoty, pravdepodobnosti) {
  plot(hodnoty, pravdepodobnosti,
    type = "h", lwd = 2,
    xlab = "x", ylab = "p(x)"
  )
  points(hodnoty, pravdepodobnosti, pch = 19)
}
graf_distribucni_funkce <- function(hodnoty, pravdepodobnosti) {
  plot(stepfun(hodnoty, c(0, cumsum(pravdepodobnosti))),
    xlab = "x", ylab = "F(x)", main = "Distribuční funkce"
  )
}

# ## Výpočetní postup pro diskrétní veličinu
#
# Je-li zadána distribuční funkce s uspořádanými body skoku $x_1<\cdots<x_m$, získáme jednotlivé
# hmotnosti jako velikosti skoků
# $$
# p(x_i)=F(x_i)-F(x_i^-).
# $$
# V konečné tabulce proto odečteme sousední hladiny pomocí `diff()` a ověříme nezápornost i součet
# jedna. Opačným směrem vytváří `cumsum()` hodnoty distribuční funkce. Před `stepfun()` musejí být
# hodnoty seřazené; při transformaci, která sloučí více původních hodnot do jednoho bodu, nejprve
# sečteme jejich pravděpodobnosti.
#
# Pro transformaci $Y=g(X)$ ponecháme každé nové hodnotě součet hmotností všech jejích vzorů:
# $$
# P(Y=y)=\sum_{x_i:\,g(x_i)=y}p(x_i).
# $$
# To je důležité například pro druhou mocninu, která může sloučit $x$ a $-x$. Pro lineární
# transformaci $Y=aX+b$ navíc platí
# $$
# E(Y)=aE(X)+b,\qquad D(Y)=a^2D(X),
# $$
# a modus získáme transformací modálních hodnot jen tehdy, když je zobrazení na nosiči prosté. V
# obecném případě znovu porovnáme sloučené hmotnosti.
#
# U několika nezávislých jevů sestavíme hmotnosti součinem pravděpodobností jednotlivých výsledků a
# sečteme alternativy vedoucí ke stejné hodnotě veličiny. Nezávislost musí být součástí modelu; ze
# samotných okrajových pravděpodobností ji nelze odvodit.

# ### Názvy a grafické pomůcky v původních podkladech
#
# Původní pomocné funkce `pravd.f()` a `dist.f()` kreslily pravděpodobnostní a distribuční funkci.
# Zde mají stejné úlohy srozumitelnější názvy `graf_pravdepodobnosti()` a
# `graf_distribucni_funkce()`. Původní `axis()` ručně doplňovala osy (`side` vybírá stranu, `at`
# polohy značek a `labels` jejich popisky). Jednodušší grafy níže ponechávají základní popisky os;
# pravděpodobnostní model se tím nemění.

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
# | `cumsum()` | `x` | Vytvoříme kumulativní součty pravděpodobností pro distribuční funkci. |
# | `diff()` | `x` | Spočteme rozdíly sousedních hodnot, například skoky distribuční funkce. |
# | `max()` | `…` | Najdeme největší (`max`) nebo nejmenší (`min`) hodnotu. |
# | `order()` | `…` | Získáme pořadí indexů pro společné seřazení hodnot a jejich pravděpodobností.
# |
# | `sort()` | `x` | Seřadíme hodnoty vektoru. |
# | `unique()` | `x` | Vybereme různé hodnoty bez opakování. |
# | `which.max()` | `x` | Najdeme index největší pravděpodobnosti, a tedy jeden modus. |
# | `round()` | `x`, `digits` | Zaokrouhlíme až výsledný výstup na zadaný počet desetinných míst. |
# | `seq_along()` | `along.with` | Vytvoříme bezpečnou posloupnost indexů podle objektu nebo
# zadaného počtu. |
# | `stepfun()` | `x`, `y` | Sestavíme schodovou funkci pro distribuční funkci diskrétní veličiny. |
# | `graf_pravdepodobnosti()` | `hodnoty`, `pravdepodobnosti` | Naše pomocná funkce vykreslí hodnoty
# diskrétní veličiny a jejich pravděpodobnosti. |
# | `graf_distribucni_funkce()` | `hodnoty`, `pravdepodobnosti` | Naše pomocná funkce vykreslí
# kumulativní pravděpodobnosti jako schodovou funkci. |
# | `plot()` | `x`, `y`, `type`, `lwd`, `xlab`, `ylab`, `main` | Vykreslíme body, spojnicový graf,
# schodovou funkci nebo objekt statistického modelu. |
# | `points()` | `x`, `…`, `pch` | Doplníme do již vytvořeného grafu body, například hodnoty
# pravděpodobností. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv2).
#
# ### 1. Hodinář
#
# Počet hodinek opravených za den má ve zdroji levostrannou distribuční funkci se skoky v bodech 5,
# 6, 7, 8 a 9. V naší pravostranné konvenci totéž rozdělení zapíšeme
# $$F(x)=\begin{cases}
# 0,&x<5,\\
# 0{,}1,&5\leq x<6,\\
# 0{,}3,&6\leq x<7,\\
# 0{,}7,&7\leq x<8,\\
# 0{,}9,&8\leq x<9,\\
# 1,&x\geq9.
# \end{cases}$$
#
# - **a)** Určete pravděpodobnost opravy právě deseti hodinek.
#
# - **b)** Určete pravděpodobnost opravy alespoň sedmi.
#
# - **c)** Určete střední hodnotu, směrodatnou odchylku a modus.
#
# - **d)** Hodinář si dá za odměnu $S=X^2$ dýňových semínek. Určete pravděpodobnostní funkci,
# střední hodnotu, směrodatnou odchylku a modus $S$.
#
# **Postup.** Hmotnosti získáme rozdílem sousedních hladin distribuční funkce. Deset hodinek je mimo
# obor možných hodnot.

# a) Zadání: určete pravděpodobnost opravy právě deseti hodinek.
# Řešení: Rozdíly hladin distribuční funkce dávají hmotnosti; hodnota 10 leží mimo nosič.
hodnoty <- 5:9
pravdepodobnosti <- diff(c(0, 0.1, 0.3, 0.7, 0.9, 1))
data.frame(hodnoty, pravdepodobnosti)
sum(pravdepodobnosti[hodnoty == 10])

# b) Zadání: určete pravděpodobnost opravy alespoň sedmi hodinek.
# Řešení: Sečteme pravděpodobnosti hodnot 7, 8 a 9.
sum(pravdepodobnosti[hodnoty >= 7])

# c) Zadání: určete střední hodnotu, směrodatnou odchylku a modus počtu oprav.
# Řešení: Použijeme vážené momenty a pro modus vybereme hodnotu s největší hmotností.
stredni_hodnota <- sum(hodnoty * pravdepodobnosti)
rozptyl <- sum(hodnoty^2 * pravdepodobnosti) - stredni_hodnota^2
c(stredni_hodnota = stredni_hodnota, smerodatna_odchylka = sqrt(rozptyl))
hodnoty[pravdepodobnosti == max(pravdepodobnosti)]

# d) Zadání: pro S = X^2 určete pravděpodobnostní funkci, charakteristiky a modus.
# Řešení: Transformujeme každou možnou hodnotu X; protože jsou kladné, transformace neslučuje body.
seminka <- hodnoty^2
data.frame(seminka, pravdepodobnosti)
stredni_hodnota_seminek <- sum(seminka * pravdepodobnosti)
rozptyl_seminek <- sum(seminka^2 * pravdepodobnosti) - stredni_hodnota_seminek^2
c(
  stredni_hodnota = stredni_hodnota_seminek,
  smerodatna_odchylka = sqrt(rozptyl_seminek)
)
seminka[pravdepodobnosti == max(pravdepodobnosti)]

# ### 2. Novorozenecká žloutenka
#
# V modelu převzatém ze zadání má každý donošený novorozenec pravděpodobnost žloutenky 0,49.
#
# - **a)** Popište rozdělení indikátoru X (1 při výskytu, jinak 0), jeho střední hodnotu a
# směrodatnou odchylku.
#
# - **b)** Pro šest nezávislých novorozenců určete rozdělení počtu Y s výskytem žloutenky, jeho
# střední hodnotu, směrodatnou odchylku a modus.
#
# - **c)** Určete pravděpodobnost alespoň čtyř výskytů.
#
# **Postup.** X má alternativní rozdělení, Y binomické. Hodnotu 0,49 zde bereme jako zadaný parametr
# početního modelu.

# a) Zadání: popište indikátor výskytu žloutenky a jeho charakteristiky.
# Řešení: Indikátor má alternativní rozdělení s parametrem 0,49.
pravdepodobnost <- 0.49
x <- 0:1
p_x <- c(1 - pravdepodobnost, pravdepodobnost)
data.frame(x, p_x)
c(
  stredni_hodnota = pravdepodobnost,
  smerodatna_odchylka = sqrt(pravdepodobnost * (1 - pravdepodobnost))
)

# b) Zadání: pro šest novorozenců určete rozdělení počtu výskytů a jeho charakteristiky.
# Řešení: Součet šesti nezávislých indikátorů má binomické rozdělení.
y <- 0:6
p_y <- choose(6, y) * pravdepodobnost^y * (1 - pravdepodobnost)^(6 - y)
data.frame(y, p_y)
c(
  stredni_hodnota = sum(y * p_y),
  smerodatna_odchylka = sqrt(sum(y^2 * p_y) - sum(y * p_y)^2)
)
y[p_y == max(p_y)]
graf_pravdepodobnosti(y, p_y)

# c) Zadání: určete pravděpodobnost alespoň čtyř výskytů.
# Řešení: Sečteme binomické hmotnosti pro Y nejméně 4.
sum(p_y[y >= 4])

# ## Původní ze sbírky

# ### Příklad 1.
# Majitel servisního střediska nabídl prodejně automobilů, která si zřídila autopůjčovnu své
# služby. Za každý automobil zapůjčený jeho prostřednictvím obdrží od autopůjčovny 500,- Kč.
# Zároveň se však zavázal, že každý den investuje do údržby zapůjčených automobilů 800,- Kč.
# Počet automobilů zapůjčených prostřednictvím servisního střediska za 1 den je popsán následující
# pravděpodobnostní funkcí:
#
# | x | 0 | 1 | 2 | 3 | 4 | 5 | 6 |
# | --- | --- | --- | --- | --- | --- | --- | --- |
# | p(x) | 0,01 | 0,40 | 0,25 | 0,15 | 0,10 | ? | 0,03 |
#
#
#
# **1. a)**  Hodnota pravděpodobnostní funkce pro 5 automobilů byla špatně čitelná. Určete ji:

# a) Zadání: dopočítejte chybějící hmotnost a zakreslete pravděpodobnostní funkci.
# Řešení: Hmotnost doplníme do jedné a pak vykreslíme všechny hodnoty.
x <- c(0, 1, 2, 3, 4, 5, 6)
p <- c(0.01, 0.40, 0.25, 0.15, 0.10, 0, 0.03)
1 - sum(p) # počítačová aritmetika zde může zlobit
round(1 - sum(p), digits = 2) # zaokrouhlíme na setiny
p[6] <- round(1 - sum(p), digits = 2) # zápis pro x=5 je 6-tá pozice
p
graf_pravdepodobnosti(x, p)

# **1. b)**
# Určete a zakreslete distribuční funkci náhodné veličiny X, která je definována jako počet
# zapůjčených automobilů.

# b) Zadání: určete a zakreslete distribuční funkci počtu automobilů.
# Řešení: Kumulujeme pravděpodobnosti v rostoucím pořadí hodnot.
p
distribucni_hodnoty <- cumsum(p)
distribucni_hodnoty
graf_distribucni_funkce(x, p)

# **1. c)**
# Určete střední hodnotu, rozptyl, směrodatnou odchylku a modus počtu zapůjčených automobilů během
# jednoho dne.

# c) Zadání: určete charakteristiky a modus počtu automobilů.
# Řešení: Charakteristiky získáme z prvních dvou momentů a modus z maxima hmotnosti.
# Střední hodnota
x * p
stredni_hodnota_x <- sum(x * p)
stredni_hodnota_x
# Rozptyl
druhy_moment <- sum(x * x * p) # druhý obecný moment
rozptyl_x <- druhy_moment - stredni_hodnota_x^2
rozptyl_x
# Směrodatná odchylka
odchylka_x <- sqrt(rozptyl_x)
odchylka_x
# modus
x[which.max(p)]

# **1. d)**
# Určete pravděpodobnostní funkci a distribuční funkci náhodné veličiny $Z$, která je definována
# jako zisk majitele servisu.

# d) Zadání: určete pravděpodobnostní a distribuční funkci zisku Z.
# Řešení: Lineární transformaci aplikujeme na hodnoty X; jejich pravděpodobnosti se nemění.
z <- 500 * x - 800
z
graf_pravdepodobnosti(z, p)
# Distribuční funkce
graf_distribucni_funkce(z, p)

# **1. e)**
# Určete střední hodnotu, směrodatnou odchylku a modus zisku majitele servisu ze zapůjčených
# automobilů během jednoho dne.

# e) Zadání: určete charakteristiky a modus zisku.
# Řešení: Použijeme transformační vztahy pro střední hodnotu a rozptyl.
# použijeme vzorec pro střední hodnotu a rozptyl
# E(aX + b) = aE(X) + b
# D(aX + b) = a^2D(X)

stredni_hodnota_z <- 500 * stredni_hodnota_x - 800
stredni_hodnota_z

rozptyl_z <- 500^2 * rozptyl_x
rozptyl_z

odchylka_z <- sqrt(rozptyl_z)
odchylka_z

# modus
z[which.max(p)]

# **1. f)**
# Určete pravděpodobnost, že v daný den nebude majitel autoservisu prodělávat (kladný zisk).

# f) Zadání: určete pravděpodobnost kladného zisku.
# Řešení: Sečteme hmotnosti těch hodnot, pro které je Z kladné.
# příjem převýší výdaje, když je zisk kladný
p
z > 0
sum(p[z > 0])

# ### Příklad č. 2
# Pro distribuční funkci náhodné veličiny $X$ platí:
#
# $F(x)=\begin{cases}
# 0   &      x < -1 \\
# 0.3 & -1 \leq x < 0 \\
# 0.7 &  0 \leq x < 1 \\
# 1   & 1 \leq x
# \end{cases}$
#
# **2. a)**
# Určete pravděpodobnostní funkci náhodné veličiny $X$, její střední hodnotu a směrodatnou odchylku.

# a) Zadání: určete pravděpodobnostní funkci X a jeho charakteristiky.
# Řešení: Hmotnosti jsou skoky distribuční funkce; momenty spočteme z těchto hmotností.
distribucni_hodnoty <- c(0, 0.3, 0.7, 1)
distribucni_hodnoty
x <- c(-1, 0, 1)
x
p <- diff(distribucni_hodnoty)
x
p
graf_pravdepodobnosti(x, p)
graf_distribucni_funkce(x, p)
# střední hodnota
stredni_hodnota_x <- sum(x * p)
stredni_hodnota_x
# rozptyl
druhy_moment <- sum(x * x * p)
rozptyl_x <- druhy_moment - stredni_hodnota_x^2
rozptyl_x
# směrodatná odchylka
odchylka_x <- sqrt(rozptyl_x)
odchylka_x

# **2. b)**
# Náhodná veličina $Y = 1 − 3X$, určete $P(y), F(y), E(Y), D(Y)$.

# b) Zadání: pro Y = 1 - 3X určete rozdělení a charakteristiky.
# Řešení: Transformované hodnoty seřadíme s odpovídajícími hmotnostmi a využijeme lineární vztahy momentů.
y <- 1 - 3 * x
graf_pravdepodobnosti(y, p)
# Před výpočtem distribuční funkce seřadíme hodnoty i jejich pravděpodobnosti.
y
p
y
sort(y)
poradi <- order(y) # funkce order vrátí indexy setřízeného pořadí
poradi
y <- y[poradi]
p_y <- p[poradi]
p_y
graf_distribucni_funkce(y, p_y)
# zde stále můžeme použít vzorec pro střední hodnotu a rozptyl
# E(aX + b) = aE(X) + b
# D(aX + b) = a^2D(X)

stredni_hodnota_y <- 1 - 3 * stredni_hodnota_x
stredni_hodnota_y

rozptyl_y <- 3^2 * rozptyl_x
rozptyl_y

odchylka_y <- sqrt(rozptyl_y)
odchylka_y

# **2. c)**
# Náhodná veličina $W = 3X^2$, určete $P(w), F(w), E(W), D(W)$.

# c) Zadání: pro W = 3X^2 určete rozdělení a charakteristiky.
# Řešení: Stejné transformované hodnoty sloučíme součtem jejich pravděpodobností.
w <- 3 * x * x
w
# Transformace X^2 sloučí hodnoty -1 a 1. Nejprve jejich pravděpodobnosti sečteme.
data.frame(w, p)
# distribuční funkce opět vypadá rozbitě, máme duplicitní hodnoty ve w

w
ruzna_w <- unique(w)
ruzna_w
serazena_w <- sort(ruzna_w)
serazena_w
# ale jak se změní pravděpodobnosti?
p_w <- serazena_w * 0 # inicializace pole o stejné velikosti
for (i in seq_along(serazena_w)) {
  p_w[i] <- sum(p[w == serazena_w[i]])
}
p_w
graf_pravdepodobnosti(serazena_w, p_w)
graf_distribucni_funkce(serazena_w, p_w)
# charakteristiky

stredni_hodnota_w <- sum(serazena_w * p_w)
stredni_hodnota_w

rozptyl_w <- sum(serazena_w * serazena_w * p_w) - stredni_hodnota_w^2
rozptyl_w

odchylka_w <- sqrt(rozptyl_w)
odchylka_w

# ### Příklad 3.
# V dílně jsou dva stroje pracující nezávisle na sobě. Pravděpodobnost poruchy prvního stroje
# je 0,2, pravděpodobnost poruchy druhého stroje je 0,3. Náhodná veličina $X$ je definována jako
# počet současně porouchaných strojů. Určete:
#
# **3. a)**
# pravděpodobnostní funkci náhodné veličiny $X$,

# a) Zadání: určete pravděpodobnostní funkci počtu porouchaných strojů.
# Řešení: Z nezávislosti sestavíme pravděpodobnosti nuly, jedné a dvou poruch a ověříme jejich součet.
x <- c(0, 1, 2)
x
p1 <- 0.2
p2 <- 0.3
p <- x * 0
# spočteme jednotlivé pravděpodobnosti počtu porouchaných strojů
p[1] <- (1 - p1) * (1 - p2) # 0 porouchaných tedy oba v provozu
p[3] <- p1 * p2 # 2 tedy porouchané oba
p
1 - sum(p)
p[2] <- (1 - p1) * p2 + p1 * (1 - p2) # právě jeden - buď první nebo druhý
p
sum(p)
graf_pravdepodobnosti(x, p)

# **3. b)**
# distribuční funkci náhodné veličiny $X$,

# b) Zadání: určete distribuční funkci počtu porouchaných strojů.
# Řešení: Kumulované hmotnosti vykreslíme jako pravostrannou schodovou funkci.
graf_distribucni_funkce(x, p)

# **3. c)**
# střední hodnotu a rozptyl náhodné veličiny $X$.

# c) Zadání: určete střední hodnotu a rozptyl počtu poruch.
# Řešení: Použijeme první a druhý moment diskrétního rozdělení.
# charakteristiky
stredni_hodnota_x <- sum(x * p)
stredni_hodnota_x

druhy_moment <- sum(x * x * p)
rozptyl_x <- druhy_moment - stredni_hodnota_x^2
rozptyl_x

odchylka_x <- sqrt(rozptyl_x)
odchylka_x
