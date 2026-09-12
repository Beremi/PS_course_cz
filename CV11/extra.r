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
