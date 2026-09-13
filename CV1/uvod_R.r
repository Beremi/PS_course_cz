# Generováno z CV1/uvod_R.ipynb. Upravujte zdrojový notebook.


# # Cvičení 1 — Stručný úvod do R
#
# Michal Béreš, Adéla Vrtková, Martina Litschmannová

# Nejprve vyzkoušíme výpočty, přiřazení a základní datové struktury. Buňky spouštíme postupně shora
# dolů. Desetinná čísla zapisujeme s tečkou; komentář začíná znakem `#`.
#
# ## Základní výpočty a datové typy

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

# jednoduché početní operace
2 + 4
5 / 2

# POZOR na závorky! Pro počítání se používají pouze kulaté!
# Hranaté a složené mají v R jinou funkci!
(((10 + 2) * (340 - 33)) - 2) / 3

# kombinační číslo, faktoriály
choose(10, 2)
factorial(4)

cislo <- 2 + 3
class(cislo)

text <- "pismenko"
class(text)

podminka <- 1 > 3
class(podminka)

komplexni_cislo <- 3 + 1i
class(komplexni_cislo)

# ## Datové struktury
#
# - Vektor (`vector`) je posloupnost prvků stejného typu. Sám o sobě nemá řádkovou ani sloupcovou
# orientaci.
# - Faktor (`factor`) reprezentuje kategoriální proměnnou pomocí úrovní.
# - Matice (`matrix`) má řádky a sloupce; všechny prvky mají stejný typ.
# - Datový rámec (`data.frame`) obsahuje stejně dlouhé sloupce, které mohou mít různé typy.
# - Seznam (`list`) může obsahovat různé objekty.
#
# Indexování v R začíná jedničkou.

hodnoty <- c(3, 4, 6, 7)
hodnoty[2]

# další možnosti
rep(1, 4) # vytvoří vektor se čtyřmi jedničkami

seq(1, 10, 2) # posloupnost od 1 do 10 s krokem 2

1:10 # posloupnost od 1 do 10 s krokem 1

kategorie <- c("A", "B", "C", "D")
kategorie

class(kategorie)

kategorie <- factor(kategorie)
kategorie
levels(kategorie)

# Matice převádí faktor na jeho celočíselné kódy.
cbind(hodnoty, as.integer(kategorie))
# Datový rámec zachová číselný i kategoriální sloupec.
data.frame(hodnoty, kategorie)

rbind(hodnoty, as.integer(kategorie))

c(hodnoty, 8, 9) # spojení číselných vektorů

# definování matice
matice_a <- matrix(c(3, 4, 6, 7, 3, 2), nrow = 2, ncol = 3)
matice_b <- matrix(c(3, 4, 6, 7, 3, 2), nrow = 2, ncol = 3, byrow = TRUE)
matice_c <- matrix(c(3, 4, 6, 7, 3, 2), nrow = 3, ncol = 2)

matice_b

matice_b[1, 3]

matice_a[1, ]

matice_a[, 2:3]

# diagonální matice
diag(4)

diag(4, 2)

# operace s maticemi - pozor na maticové násobení -> %*%
matice_a + matice_b

matice_a - matice_b

matice_a * matice_b

matice_a %*% matice_c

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
# | `c()` | `…` | Spojíme hodnoty do vektoru, například počty nebo pravděpodobnosti. |
# | `as.integer()` | `x` | Převedeme hodnoty na celá čísla a ukážeme rozdíl datových typů. |
# | `class()` | `x` | Zjistíme třídu objektu a způsob, jak s ním R pracuje. |
# | `cbind()`, `rbind()` | `…` | Spojíme stejně dlouhé údaje po sloupcích (`cbind`) nebo řádcích
# (`rbind`). |
# | `data.frame()` | `…` | Vytvoříme tabulku se sloupci, které mohou mít různé datové typy. |
# | `matrix()` | `data`, `nrow`, `ncol`, `byrow` | Uspořádáme hodnoty do matice; rozměry a pořadí
# plnění zadáme explicitně. |
# | `diag()` | `x`, `nrow` | Vytvoříme diagonální matici nebo získáme její diagonálu. |
# | `factor()` | `x` | Převedeme kategorii na faktor pro četnosti, seskupení a statistické modely. |
# | `levels()` | `x` | Zjistíme nebo nastavíme úrovně faktoru. |
# | `rep()` | `x`, `…` | Zopakujeme hodnoty při vytváření dat a skupin. |
# | `seq()` | `…` | Vytvoříme posloupnost hodnot, například osu grafu. |
# | `factorial()` | `x` | Spočteme faktoriál; používáme jej také uvnitř vlastních kombinatorických
# funkcí. |
# | `choose()` | `n`, `k` | Spočteme kombinační číslo; v kombinatorických řešeních jej zastupuje
# funkce `kombinace()`. |
# | `par()` | `bg` | Nastavíme vzhled základních grafů, zejména bílé pozadí a rozložení panelů. |
# | `pdf.options()` | `bg` | Nastavíme bílé pozadí nových grafických zařízení používaných
# notebookem. |
