# Generováno z CV5/nahodny_vektor.ipynb. Upravujte zdrojový notebook.


# # Cvičení 5 — Náhodný vektor
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková
#
# ## Sdružené rozdělení
#
# Pro vektor $Z=(Y,X)^T$ používáme $F_Z(y,x)=P(Y\leq y,X\leq x)$. Sdružené pravděpodobnosti jsou
# nezáporné a jejich součet je jedna. Marginální rozdělení získáme součty přes druhou proměnnou.
# Podmíněné pravděpodobnosti dělíme pravděpodobností podmínky, která musí být kladná.
#
#
# ## Výpočetní postup pro náhodný vektor
#
# Pro diskrétní dvojici $(Y,X)$ zapisujeme sdruženou pravděpodobnostní funkci $p_{Y,X}(y_i,x_j)$.
# Chybějící hmotnost dopočítáme z podmínky
# $$
# \sum_i\sum_j p_{Y,X}(y_i,x_j)=1.
# $$
# Sdružená distribuční funkce je součet hmotností v levém dolním obdélníku,
# $$
# F_{Y,X}(y,x)=\sum_{y_i\leq y}\sum_{x_j\leq x}p_{Y,X}(y_i,x_j).
# $$
# V matici tedy vybíráme současně odpovídající řádky a sloupce a jejich hodnoty sečteme.
#
# Marginální hmotnosti získáme součtem přes druhou veličinu; v R tomu odpovídají `rowSums()` a
# `colSums()`. Podmíněné rozdělení například
# $$
# p_{X\mid Y}(x_j\mid y_i)=\frac{p_{Y,X}(y_i,x_j)}{p_Y(y_i)},\qquad p_Y(y_i)>0,
# $$
# vznikne vydělením celého řádku jeho řádkovým součtem. Analogicky normalizujeme sloupce pro $Y\mid
# X$.
#
# Charakteristiky $X$ a $Y$ počítáme z marginálních rozdělení. Pro závislost dvojice použijeme
# $$
# E(XY)=\sum_i\sum_j x_jy_i p_{Y,X}(y_i,x_j),\qquad
# \operatorname{Cov}(X,Y)=E(XY)-E(X)E(Y),
# $$
# $$
# \rho_{X,Y}=\frac{\operatorname{Cov}(X,Y)}{\sqrt{D(X)D(Y)}},
# $$
# pokud jsou oba rozptyly kladné. Nulová kovariance obecně neznamená nezávislost; diskrétní veličiny
# jsou nezávislé právě tehdy, když se všechny sdružené hmotnosti rozloží jako $p_X(x_j)p_Y(y_i)$.
#

# ### Pojmenování rozměrů matice
#
# Původní zápis `dimnames()` čte nebo nastavuje názvy obou rozměrů matice najednou; při nastavení
# dostává seznam názvů řádků a sloupců. V tomto notebooku je zadáváme při vytvoření matice a podle
# potřeby používáme `rownames()` a `colnames()`. Názvy pomáhají správně rozlišit hodnoty obou
# náhodných veličin při výběru buněk.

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
# | `distribucni_funkce()` | `mez_y`, `mez_x` | Nová lokální definice sdružené distribuční funkce:
# sečteme pravděpodobnosti v obdélníku Y≤mez_y, X≤mez_x. Má jiné argumenty než stejnojmenná
# jednorozměrná funkce v CV4. |
# | `colSums()`, `rowSums()` | `x` | Sečteme řádky nebo sloupce sdružené tabulky a získáme okrajové
# pravděpodobnosti. |
# | `list()` | `…` | Uložíme související výsledky do pojmenovaného seznamu. |

# ## Původní ze sbírky
#
# ### Zadání
#
# Vektor $Z=(Y,X)^T$ má sdruženou pravděpodobnostní funkci:
#
# | $Y\backslash X$ | 3 | 5 | 7 |
# | --- | ---: | ---: | ---: |
# | 1 | 0,01 | 0,04 | 0,12 |
# | 2 | 0,02 | 0,16 | 0,07 |
# | 3 | 0,03 | ? | 0,06 |
# | 4 | 0,25 | 0,05 | 0,01 |
#
# Určete
#
# - **a)** chybějící hodnotu,
#
# - **b)** sdruženou distribuční funkci,
#
# - **c)** marginální rozdělení,
#
# - **d)** podmíněné pravděpodobnosti a rozdělení,
#
# - **e)** základní charakteristiky X a Y,
#
# - **f)** $E(X\mid Y=2)$,
#
# - **g)** kovarianci a korelaci.

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

x <- c(3, 5, 7)
y <- c(1, 2, 3, 4)
pravdepodobnosti <- matrix(c(
  0.01, 0.04, 0.12,
  0.02, 0.16, 0.07,
  0.03, 0,    0.06,
  0.25, 0.05, 0.01
), nrow = 4, byrow = TRUE, dimnames = list(y, x))

# a) Zadání: dopočítejte chybějící sdruženou pravděpodobnost.
# Řešení: Chybějící hmotnost je doplněk součtu všech známých buněk tabulky do jedné.
# Buňka je opakovatelná: chybějící pozici před dopočtem vyloučíme.
pravdepodobnosti["3", "5"] <- 1 - sum(pravdepodobnosti[-3, ]) -
  sum(pravdepodobnosti[3, -2])
pravdepodobnosti
sum(pravdepodobnosti)

# ### b) Distribuční funkce
#
# Pro libovolné meze sečteme pravděpodobnosti v odpovídajících řádcích a sloupcích. V prvním
# argumentu je mez pro Y.

# b) Zadání: určete sdruženou distribuční funkci.
# Řešení: Pro každou dvojici mezí sečteme hmotnosti v odpovídajícím levém dolním obdélníku.
distribucni_funkce <- function(mez_y, mez_x) {
  sum(pravdepodobnosti[y <= mez_y, x <= mez_x, drop = FALSE])
}
distribucni_funkce(2.8, 7.1)
# Tabulka hladin: řádky (-Inf,1), [1,2), [2,3), [3,4), [4,Inf);
# sloupce (-Inf,3), [3,5), [5,7), [7,Inf).
hladiny <- matrix(0, nrow = 5, ncol = 4)
meze_y <- c(0, 1, 2, 3, 4)
meze_x <- c(2, 3, 5, 7)
for (i in seq_along(meze_y)) {
  for (j in seq_along(meze_x)) {
    hladiny[i, j] <- distribucni_funkce(meze_y[i], meze_x[j])
  }
}
hladiny

# ### c) Marginální rozdělení

# c) Zadání: určete marginální rozdělení X a Y.
# Řešení: Sečteme sdružené hmotnosti přes řádky a sloupce a kumulujeme je.
p_x <- colSums(pravdepodobnosti)
p_y <- rowSums(pravdepodobnosti)
data.frame(x, p_x, distribucni_funkce = cumsum(p_x))
data.frame(y, p_y, distribucni_funkce = cumsum(p_y))

# ### d) Podmíněné pravděpodobnosti a rozdělení
#
# Určíme $P(Y>2{,}1\mid X<5{,}3)$, $P(X=5\mid Y=1)$ a obě celé podmíněné tabulky.

# d) Zadání: určete zadané podmíněné pravděpodobnosti a obě podmíněná rozdělení.
# Řešení: Každý řádek či sloupec vydělíme kladnou marginální pravděpodobností podmínky.
sum(pravdepodobnosti[y > 2.1, x < 5.3]) / sum(pravdepodobnosti[, x < 5.3])
pravdepodobnosti["1", "5"] / p_y["1"]
p_x_podminene_y <- pravdepodobnosti
p_y_podminene_x <- pravdepodobnosti
for (i in seq_along(y)) {
  p_x_podminene_y[i, ] <- pravdepodobnosti[i, ] / p_y[i]
}
for (j in seq_along(x)) {
  p_y_podminene_x[, j] <- pravdepodobnosti[, j] / p_x[j]
}
p_x_podminene_y
rowSums(p_x_podminene_y)
p_y_podminene_x
colSums(p_y_podminene_x)

# ### e) Střední hodnoty a rozptyly

# e) Zadání: určete střední hodnoty a rozptyly X a Y.
# Řešení: Použijeme první a druhé momenty obou marginálních rozdělení.
stredni_hodnota_x <- sum(x * p_x)
stredni_hodnota_y <- sum(y * p_y)
rozptyl_x <- sum(x^2 * p_x) - stredni_hodnota_x^2
rozptyl_y <- sum(y^2 * p_y) - stredni_hodnota_y^2
c(
  stredni_hodnota_x = stredni_hodnota_x, rozptyl_x = rozptyl_x,
  stredni_hodnota_y = stredni_hodnota_y, rozptyl_y = rozptyl_y
)

# ### f) Podmíněná střední hodnota

# f) Zadání: určete E(X | Y = 2).
# Řešení: Hodnoty X vážíme podmíněnými pravděpodobnostmi v řádku Y = 2.
sum(x * p_x_podminene_y["2", ])

# ### g) Kovariance a korelace
#
# Vypočteme E(XY) a odečteme součin středních hodnot. Korelace je kovariance dělená součinem
# kladných směrodatných odchylek.

# g) Zadání: určete kovarianci a korelaci X a Y.
# Řešení: Nejprve spočteme E(XY), odečteme E(X)E(Y) a standardizujeme směrodatnými odchylkami.
stredni_hodnota_xy <- 0
for (i in seq_along(y)) {
  for (j in seq_along(x)) {
    stredni_hodnota_xy <- stredni_hodnota_xy + x[j] * y[i] * pravdepodobnosti[i, j]
  }
}
kovariance <- stredni_hodnota_xy - stredni_hodnota_x * stredni_hodnota_y
c(kovariance = kovariance, korelace = kovariance / sqrt(rozptyl_x * rozptyl_y))
