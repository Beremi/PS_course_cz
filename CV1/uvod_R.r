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
