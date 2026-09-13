# Generováno z CV11/extra.ipynb. Upravujte zdrojový notebook.


# # Cvičení 11 — Rozšíření: post-hoc analýza
#
# Michal Béreš
#
# Nepovinný notebook ukazuje párová srovnání po ANOVĚ a Kruskalově–Wallisově testu.

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

set.seed(123)
suppressPackageStartupMessages(library(dplyr))
data <- readxl::read_excel("data/snehurka.xlsx")
data$typ <- factor(data$typ)
head(data)

# ## Parametrická větev
#
# ANOVA testuje shodu středních hodnot při nezávislosti, přibližné normalitě reziduí a shodě
# rozptylů. Po globálním testu použijeme Tukeyho párová srovnání.

model <- aov(hodnota ~ typ, data = data)
summary(model)
TukeyHSD(model)$typ

data %>%
  group_by(typ) %>%
  summarise(prumer = mean(hodnota), .groups = "drop") %>%
  mutate(efekt_vuci_celku = prumer - mean(data$hodnota))

# ## Neparametrická větev
#
# Kruskalův–Wallisův test porovnává rozdělení. Výklad jako porovnání mediánů vyžaduje obdobný tvar.
# Dunnův post-hoc test používá Bonferroniho korekci.

kruskal.test(hodnota ~ typ, data = data)
data %>% rstatix::dunn_test(hodnota ~ typ, p.adjust.method = "bonferroni")

data %>%
  group_by(typ) %>%
  summarise(median = median(hodnota), .groups = "drop") %>%
  mutate(rozdil_od_celkoveho_medianu = median - median(data$hodnota))

# ## Interpretace
#
# Globální test ukáže, zda je rozdíl někde mezi skupinami. Korigovaná párová srovnání určí konkrétní
# dvojice. Statistická významnost sama nevyjadřuje velikost ani praktickou důležitost rozdílu.

# ## Jak číst další funkce z původních podkladů
#
# | Původní funkce | K čemu sloužila a jak souvisí s tímto notebookem |
# | --- | --- |
# | `FSA::dunnTest()` | Dunnova párová srovnání, zde prováděná přes `rstatix::dunn_test()`. Při
# srovnání výstupů sjednotíme oboustrannost a korekci: původní argument `method` odpovídá volbě
# `p.adjust.method`. Samotné výchozí nastavení nemusí být shodné. |
# | `rcompanion::cldList()` | Z tabulky dvojic (`comparison`) a jejich korigovaných p-hodnot
# (`p.value`) sestaví písmenové označení skupin při hladině `threshold`. Společné písmeno znamená,
# že nebyl zjištěn rozdíl, nikoli že byla prokázána rovnost. Nejde o další test. |
# | `stringi::stri_detect_fixed()` | Hledání pevného textu: ve `str` vyhledá `pattern`. V původním
# pomocném kódu vybíralo názvy dvojic; nemění statistický výpočet. |
#
# Přímé tabulky párových výsledků níže zachovávají informaci, kterou by písmena zjednodušila. Funkce
# z tabulky uvádíme pro orientaci ve starších materiálech; doplňkové balíčky FSA a rcompanion k běhu
# tohoto notebooku nejsou potřeba.
#
# Původní lokální `tabulka.phodnot()` převáděla výsledky dvojic do čtvercové matice a
# `pismenkove.schema()` z ní tvořila písmenové skupiny. Pomocná `which()` vracela indexy splněných
# podmínek při výběru dvojic. Zde ponecháváme přímo tabulku korigovaných párových testů; matice ani
# písmenové schéma nejsou jinou testovací metodou.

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
# | `aov()` | `formula` (vztah hodnoty ~ skupina), `data` | Sestavíme model klasické ANOVY pro
# srovnání středních hodnot skupin. |
# | `TukeyHSD()` | `x` | Porovnáme dvojice průměrů po klasické ANOVĚ se současnou kontrolou více
# porovnání. |
# | `kruskal.test()` | `formula` (vztah hodnoty ~ skupina), `data` | Porovnáme skupiny pořadově; bez
# dalších předpokladů výsledek neinterpretujeme jako pouhý test mediánů. |
# | `rstatix::dunn_test()` | `data`, `formula` (vztah hodnoty ~ skupina), `p.adjust.method` (korekce
# více testů) | Provedeme pořadová párová porovnání s určenou korekcí p-hodnot. |

# ---
