# Generováno z CV11/vicevyberove_testy.ipynb. Upravujte zdrojový notebook.


# # Cvičení 11 — Porovnání více výběrů
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková
#
# ---

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

set.seed(123)
suppressPackageStartupMessages(library(dplyr))
alpha <- 0.05

# ## Testovací data pro ukázku volání funkcí

# vyrobím data framy o jednom sloupci z náh. dat
a <- as.data.frame(rnorm(n = 35, mean = 107, sd = 10))
b <- as.data.frame(rnorm(n = 30, mean = 105, sd = 10))
c <- as.data.frame(rnorm(n = 40, mean = 102, sd = 10))
d <- as.data.frame(rnorm(n = 32, mean = 101, sd = 10))

# přejmenuju název sloupce
colnames(a) <- c("hodnota")
colnames(b) <- c("hodnota")
colnames(c) <- c("hodnota")
colnames(d) <- c("hodnota")

# doplním typ pro všechny data framy
a$typ <- "a"
b$typ <- "b"
c$typ <- "c"
d$typ <- "d"

# slepím po řádcích dohromady
data <- rbind(a, b, c, d)
# převedu typ na typ factor
data$typ <- as.factor(data$typ)

head(data)

boxplot(data$hodnota ~ data$typ)
# pokud jsou k dispozici nějaká OP, budu je ignorovat
# (vím, že data jsou z normálního rozdělení!)
# (vím i že mají stejný rozptyl)

# ## Přehled metod
#
# ### Bartlettův test
#
# Testuje shodu rozptylů více nezávislých skupin. Je velmi citlivý k nenormalitě, proto jej
# používáme jen při věrohodném předpokladu normality v každé skupině. Nezamítnutí shodu rozptylů
# nedokazuje.

bartlett.test(data$hodnota ~ data$typ)

# ### Leveneův test
#
# Testuje shodu skupinových rozptylů. Vyžaduje nezávislá pozorování a smysluplné skupiny; mediánová
# varianta je odolnější k nenormalitě. Ani tento test neověří nezávislost a nemá sloužit jako
# automatický přepínač mezi metodami.

rstatix::levene_test(data, hodnota ~ typ)

# ### Jednofaktorová ANOVA
#
# ANOVA testuje $H_0:\mu_1=\cdots=\mu_k$ proti alternativě, že alespoň jeden průměr je jiný.
# Předpokládá nezávislá pozorování, přibližně normální rezidua v každé skupině a shodné rozptyly.
# Welchova ANOVA shodu rozptylů nevyžaduje. Po zamítnutí globálního testu používáme předem zvolená
# nebo korigovaná post-hoc srovnání; zde Tukeyho či Gamesův–Howellův postup.

# Základní ANOVA
# H0: mu1 = mu2 = mu3 = mu4
# HA: ~H0 (negace H0)

res <- aov(data$hodnota ~ data$typ)
summary(res)

# Post-Hoc analýza

TukeyHSD(res)

# počítání efektů
library(dplyr)

# celkový průměr
prumer_vsech <- mean(data$hodnota)
prumer_vsech

# průměry ve skupinách
efekty <- data %>%
  group_by(typ) %>%
  summarize(mean_skup = mean(hodnota))

# efekty
efekty$efekt <- efekty$mean_skup - prumer_vsech

# vypsat setřízené
efekty %>% arrange(desc(efekt))

# ### Kruskalův–Wallisův test
#
# Test založený na pořadích porovnává rozdělení $k$ nezávislých skupin. Nevyžaduje normalitu ani
# symetrii. Jako test rozdílu polohy či mediánů jej lze interpretovat jen při obdobném tvaru
# rozdělení; jinak zamítnutí znamená obecnější rozdíl rozdělení. Po zamítnutí globálního testu
# používáme Dunnova párová srovnání s korekcí násobného testování.

# Základní KW test
# H0: X0.5,1 = X0.5,2 = X0.5,3 = X0.5,4
# HA: ~H0 (negace H0)

kruskal.test(data$hodnota ~ data$typ)

data %>% rstatix::dunn_test(hodnota ~ typ, p.adjust.method = "bonferroni")

# ## Volba globálního testu a navazujících srovnání
#
# Při shodných rozptylech používá klasická jednofaktorová ANOVA poměr
# $$
# F=\frac{MS_{\mathrm{mezi}}}{MS_{\mathrm{uvnitř}}}.
# $$
# V R model vytvoří `aov(hodnota ~ skupina)` a po zamítnutí globální hypotézy porovná dvojice
# `TukeyHSD()`. Bartlettův test (`bartlett.test()`) je vhodný při věrohodné normalitě; mediánový
# `rstatix::levene_test()` je vůči nenormalitě odolnější. Tyto diagnostické testy samy neurčují
# věcnou vhodnost ANOVY.
#
# Welchova ANOVA porovnává střední hodnoty nezávislých skupin bez předpokladu shodných rozptylů.
# Skupiny váží přibližně pomocí $w_j=n_j/s_j^2$ a upravuje stupně volnosti podle
# Welchovy–Satterthwaiteovy aproximace. Vyžaduje nezávislá pozorování a pro malé skupiny přibližnou
# normalitu; výrazná šikmost a odlehlé hodnoty mohou být problém. V R ji volá `oneway.test(hodnota ~
# skupina, var.equal = FALSE)`.
#
# Po zamítnutí Welchovy ANOVY použijeme Gamesův–Howellův postup. Každou dvojici průměrů
# standardizuje směrodatnou chybou založenou na samostatných skupinových rozptylech, používá
# Welchovy stupně volnosti a studentizované rozpětí pro korigované p-hodnoty a intervaly.
# `rstatix::games_howell_test()` již korekci pro rodinu dvojic obsahuje, další korekci nepřidáváme.
#
# Pokud je cílem obecné porovnání rozdělení a parametrické předpoklady nejsou věrohodné, použijeme
# `kruskal.test()`. Po zamítnutí globální hypotézy navazuje `rstatix::dunn_test()` s uvedenou
# korekcí násobného testování. Tento postup obecně neporovnává průměry a jako porovnání mediánů jej
# vykládáme jen při obdobném tvaru rozdělení.

# počítání efektů

# celkový median
median_vsech <- median(data$hodnota)
median_vsech

# mediany ve skupinách
efekty <- data %>%
  group_by(typ) %>%
  summarize(median_skup = median(hodnota))

# efekty
efekty$efekt <- efekty$median_skup - median_vsech

# vypsat setřízené
efekty %>% arrange(desc(efekt))

# ### Další zápisy z původních podkladů
#
# Původní `dunn.test::dunn.test()` provádí Dunnova párová srovnání; argumenty `x` a `g` předávají
# hodnoty a skupiny, `method` určuje korekci a `altp = TRUE` používá oboustranné p-hodnoty
# porovnávané s hladinou $\alpha$. Zde voláme `rstatix::dunn_test()` a korekci zadáváme argumentem
# `p.adjust.method`. Ke srovnání výsledků je nutné shodné nastavení, například Bonferroniho korekce;
# výchozí hodnoty různých balíčků nemusí být stejné.
#
# V původním řešení byla i `lawstat::symmetry.test()`, doplňková diagnostika symetrie vysvětlená v
# CV8. Kruskalův–Wallisův test obecné shody rozdělení symetrii nevyžaduje. Při interpretaci výsledku
# jako rozdílu mediánů potřebujeme zejména srovnatelný tvar skupinových rozdělení; série
# nezamítnutých testů symetrie tento předpoklad nedokazuje.
#
# Ve starších buňkách je i `car::leveneTest()` (vztah k rstatix vysvětluje CV10),
# `moments::skewness()` pro číselný popis šikmosti (CV6) a `is.nan()` pro rozpoznání nedefinovaného
# číselného výsledku NaN. Původní kód používal NaN při automatickém odstraňování odlehlých
# pozorování; nyní původní hodnoty zachováváme a jejich vliv posuzujeme věcně.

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
# | `summarize()` | `.data`, `…`, `.groups` | Spočteme souhrny celkem nebo po skupinách; `summarize`
# je alternativní název `summarise`. |
# | `aov()` | `formula` (vztah hodnoty ~ skupina) | Sestavíme model klasické ANOVY pro srovnání
# středních hodnot skupin. |
# | `oneway.test()` | `formula` (vztah hodnoty ~ skupina), `data`, `var.equal` (shodné rozptyly) |
# Provedeme Welchovu ANOVU bez předpokladu shodných rozptylů (`var.equal = FALSE`). |
# | `TukeyHSD()` | `x` | Porovnáme dvojice průměrů po klasické ANOVĚ se současnou kontrolou více
# porovnání. |
# | `rstatix::games_howell_test()` | `data`, `formula` (vztah hodnoty ~ skupina), `conf.level`
# (spolehlivost intervalu) | Porovnáme dvojice průměrů při neshodných rozptylech; metoda již
# zohledňuje více porovnání. |
# | `kruskal.test()` | `formula` (vztah hodnoty ~ skupina), `data` | Porovnáme skupiny pořadově; bez
# dalších předpokladů výsledek neinterpretujeme jako pouhý test mediánů. |
# | `rstatix::dunn_test()` | `data`, `formula` (vztah hodnoty ~ skupina), `p.adjust.method` (korekce
# více testů) | Provedeme pořadová párová porovnání s určenou korekcí p-hodnot. |
# | `bartlett.test()` | `formula` (vztah hodnoty ~ skupina) | Testujeme shodu rozptylů; test je
# citlivý na porušení normality. |
# | `weighted.mean()` | `x`, `w` | Spočteme celkový průměr ze skupinových průměrů vážených rozsahy
# výběrů. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv11).
#
# ### Úloha 1 — Doba hraní podle operačního systému
#
# Pro roky 2018 a 2019 a pro meziroční nárůst:
#
# - **a)** na hladině 0,01 testujte shodu polohy mezi systémy;
#
# - **b)** zkontrolujte nezávislost, odlehlé hodnoty, normalitu a homogenitu rozptylů;
#
# - **c)** zvolte ANOVU, Welchovu ANOVU nebo Kruskalův–Wallisův test;
#
# - **d)** při zamítnutí $H_0$ proveďte korigovaná párová srovnání;
#
# - **e)** doplňte bodové a 99% intervalové odhady. Kruskalův–Wallisův test obecně porovnává
# rozdělení; jako test mediánů jej vykládáme jen při obdobném tvaru.
#
# **Postup.** Pro každou ze tří veličin samostatně posoudíme skupinové grafy a označené odlehlé
# hodnoty. Vycházíme z nezávislosti různých hráčů; dva roky stejného hráče nezávislé nejsou, proto
# meziroční změnu nejprve počítáme po řádcích. Pro porovnání průměrů zde volíme Welchovu ANOVU a při
# zamítnutí Gamesova–Howellova srovnání, která připouštějí rozdílné rozptyly. U výrazně
# problematického tvaru rozdělení je třeba interpretaci průměrů znovu posoudit; nezamítnutí párového
# rozdílu není důkazem rovnosti skupin. Uvedená 1% hladina se vztahuje ke každé ze tří samostatných
# analýz, nikoli k jejich společné rodině.

# Příprava k úloze 1: načteme herní data a vypočteme meziroční nárůst po jednotlivých hráčích.
# Tři veličiny uložíme ve společném formátu pro shodné skupinové analýzy.
hraci <- readxl::read_excel("data/data_vicevyberove.xlsx", sheet = "hraci") %>%
  mutate(narust = odehrane_hod_2019 - odehrane_hod_2018)
promenne_hraci <- c("odehrane_hod_2018", "odehrane_hod_2019", "narust")
data_promenne <- lapply(promenne_hraci, function(promenna) {
  data.frame(hodnota = hraci[[promenna]], system = hraci$system)
})
names(data_promenne) <- promenne_hraci

# Úloha 1a: na hladině 0,01 testujeme shodu středních hodnot mezi systémy pro každou veličinu.
# Welchovy testy uložíme a vypíšeme jejich statistiky, stupně volnosti a p-hodnoty.
welch_testy <- lapply(data_promenne, function(data) {
  oneway.test(hodnota ~ system, data = data, var.equal = FALSE)
})
bind_rows(lapply(names(welch_testy), function(promenna) {
  test <- welch_testy[[promenna]]
  data.frame(promenna = promenna, statistika = unname(test$statistic),
    df1 = unname(test$parameter[1]), df2 = unname(test$parameter[2]), p_hodnota = test$p.value)
}))

# Úloha 1b: zkontrolujeme nezávislost, odlehlé hodnoty, normalitu a homogenitu rozptylů.
# Nezávislost zdůvodní návrh; graf, Shapirův–Wilkův a Leveneův test doplní diagnostiku.
cat("Skupiny tvoří různí hráči; dva roky téhož hráče jsou párové, proto analyzujeme rozdíl po řádcích.\n")
diagnostika <- lapply(names(data_promenne), function(promenna) {
  data <- data_promenne[[promenna]]
  par(mfrow = c(1, 1))
  boxplot(hodnota ~ system, data = data, ylab = promenna, xlab = "Systém")
  list(promenna = promenna,
    odlehla = data %>% group_by(system) %>% rstatix::identify_outliers(hodnota),
    normalita = data %>% group_by(system) %>% summarise(p_shapiro = shapiro.test(hodnota)$p.value, .groups = "drop"),
    levene = data %>% rstatix::levene_test(hodnota ~ system))
})
diagnostika

# Úloha 1c: zvolíme Welchovu ANOVU a doložíme výsledky pro všechny tři veličiny.
# Metoda porovnává průměry nezávislých systémů a připouští rozdílné skupinové rozptyly.
cat("Volíme Welchovu ANOVU, protože nevyžaduje homogenitu rozptylů.\n")
welch_testy

# Úloha 1d: při zamítnutí globálního testu provedeme korigovaná párová srovnání.
# Gamesův–Howellův postup navazuje na nerovné rozptyly a koriguje více dvojic.
post_hoc <- lapply(names(data_promenne), function(promenna) {
  if (welch_testy[[promenna]]$p.value <= 0.01) {
    vysledek <- data_promenne[[promenna]] %>%
      rstatix::games_howell_test(hodnota ~ system, conf.level = 0.99)
  } else {
    vysledek <- data.frame(zaver = "Globální H0 na hladině 0,01 nezamítnuta; post-hoc se neprovádí.")
  }
  list(promenna = promenna, vysledek = vysledek)
})
post_hoc

# Úloha 1e: doplníme bodové a 99% intervalové odhady průměrů pro každý systém a veličinu.
# V každé skupině vypočteme průměr a t-interval se stejnou požadovanou spolehlivostí.
intervaly <- lapply(names(data_promenne), function(promenna) {
  data <- data_promenne[[promenna]]
  bind_rows(lapply(split(data$hodnota, data$system), function(hodnoty) {
    interval <- t.test(hodnoty, conf.level = 0.99)$conf.int
    data.frame(n = length(hodnoty), prumer = mean(hodnoty), dolni = interval[1], horni = interval[2])
  }), .id = "system") %>% mutate(promenna = promenna, .before = 1)
})
bind_rows(intervaly)

# ## Původní ze sbírky
#
# ### Příklad 1 — Jednofaktorová ANOVA z agregovaných údajů
#
# | Skupina | Rozsah | Průměr | Výběrová směrodatná odchylka |
# | --- | ---: | ---: | ---: |
# | 1 | 40 | 300 | 33 |
# | 2 | 40 | 290 | 34 |
# | 3 | 42 | 310 | 31 |
# | Celkem | 122 | — | — |
#
# Testujeme $H_0:\mu_1=\mu_2=\mu_3$ proti alternativě, že alespoň jeden průměr je jiný.

n <- c(40, 40, 42) # rozsahy výběrů
prum <- c(300, 290, 310) # průměry v jednotlivých skupinách / třídách
s <- c(33, 34, 31) # směr. odchylky v jednotlivých skup. / třídách

n_total <- sum(n) # celkový rozsah výběrů
k <- 3 # počet tříd
df_b <- k - 1 # počet stupňů volnosti - meziskupinový
df_e <- n_total - k # počet stupňů volnosti - reziduální

# celkový průměr (pomocí váženého průměru)
prum_total <- weighted.mean(x = prum, w = n)
prum_total

# meziskupinový součet čtverců
ss_b <- sum(n * (prum - prum_total)^2)
ss_b

# reziduální součet čtverců
ss_e <- sum((n - 1) * s^2)
ss_e

# celkový součet čtverců
ss_b + ss_e

# rozptyl mezi skupinami / třídami
ms_b <- ss_b / df_b
ms_b

# rozptyl uvnitř skupin / tříd
ms_e <- ss_e / df_e
ms_e

# F-poměr
F_ratio <- ms_b / ms_e
F_ratio

# p-hodnota
p <- 1 - pf(F_ratio, df_b, df_e)
p

# Na hladině významnosti 0,05 zamítáme hypotézu o shodě středních hodnot
# tj. střední hodnoty alespoň jedné dvojice skupin se statisticky významně liší.

# odhady skupinových efektů
efekt <- prum - prum_total
efekt

# Oproti celkovému průměru vykazuje nejvíce podprůměrné výsledky skupina 2
# (o cca 10 jednotek nižší než celkový průměr). Naopak průměr skupiny 3 je
# o cca 10 jednotek vyšší než celkový průměr. Průměrné výsledky skupiny 1
# odpovídají celkovému průměru.

# ### Příklad 2.
# 122 pacientů, kteří podstoupili operaci srdce, bylo náhodně rozděleno do tří skupin.<br>
# **Skupina 1:** Pacienti dostali 50 % oxidu dusného a 50 % kyslíkové směsi nepřetržitě po dobu 24
# hodin.<br>
# **Skupina 2:** Pacienti dostali 50 % oxidu dusného a 50 % kyslíkové směsi pouze během operace.<br>
# **Skupina 3:** Pacienti nedostali žádný oxid dusný, ale dostali 35-50 % kyslíku po dobu 24
# hodin.<br>
# Data v souboru kyselina listova.xls odpovídají koncentracím soli kyseliny listové v červených
# krvinkách ve všech třech skupinách po uplynutí 24 hodin ventilace. Ověřte, zda pozorované rozdíly
# mezi koncentracemi soli kyseliny listové jsou statisticky významné, tj. zda existuje vliv složení
# směsi na sledovaný parametr.

kysel <- readxl::read_excel("data/testy_vicevyberove.xlsx", sheet = 1)
colnames(kysel) <- c("sk1", "sk2", "sk3") # přejmenování sloupců
kysel

# převod do standardního datového formátu
kysel_s <- stack(kysel)
colnames(kysel_s) <- c("hodnoty", "skupina")
kysel_s <- na.omit(kysel_s)
head(kysel_s)

boxplot(kysel_s$hodnoty ~ kysel_s$skupina)
# Data neobsahují odlehlá pozorování.

# otestujeme normalitu pomocí S.-W. testu
library(dplyr)

kysel_s %>%
  group_by(skupina) %>%
  summarise(norm_pval = shapiro.test(hodnoty)$p.value)

# Informace potřebné pro nastavení zaokrouhlování

kysel_s %>%
  group_by(skupina) %>%
  summarise(len = length(hodnoty), st_dev = sd(hodnoty))

# sd zaokrouhlujeme na 3 platné cifry
# sd a míry polohy zaokrouhlujeme na desetiny

# Ověření shody rozptylů
s2 <- kysel_s %>%
  group_by(skupina) %>%
  summarise(var = sd(hodnoty)^2)
s2 # výběrové rozptyly

max(s2$var) / min(s2$var)
# Dle krabicového grafu a informace o poměru největšího a nejmenšího
# rozptylů (<2) nepředpokládáme, že se rozptyly statisticky významně liší

# Předpoklad normality nebyl zamítnut -> Bartlettův test
bartlett.test(kysel_s$hodnoty ~ kysel_s$skupina)

# Na hladině významnosti 0,05 nelze zamítnout předpoklad o shodě rozptylů
# (Bartlettův test, x_OBS = 0,878, df = 2, p-hodnota viz výstup).

# Chceme srovnávat stř. hodnoty nezávislých výběrů z normálních rozdělení
# se stejnými rozptyly -> ANOVA
# příkaz aov() vyžaduje data ve standardním datovém formátu

vysledky <- aov(kysel_s$hodnoty ~ kysel_s$skupina)
summary(vysledky)

# Na hladině významnosti 0,05 zamítáme hypotézu o shodě středních hodnot
# (ANOVA, p-hodnota<<0,001) -> mnohonásobné porovnávání

# post-hoc analýza
TukeyHSD(vysledky)

# počítání efektů
library(dplyr)

# celkový průměr
prumer_vsech <- mean(kysel_s$hodnoty)
prumer_vsech

# průměry ve skupinách
efekty <- kysel_s %>%
  group_by(skupina) %>%
  summarize(mean_skup = mean(hodnoty))

# efekty
efekty$efekt <- efekty$mean_skup - prumer_vsech

# vypsat setřízené
efekty %>% arrange(desc(efekt))

# Považujeme-li vysoký obsah kyseliny listové za pozitivní, pak statisticky
# významně nejlepších výsledků dosáhli pacienti ze skupiny 1 (průměrný obsah
# kys. listové o cca 27 jednotek vyšší než prům. obsah kys. listové v krvi
# všech testovaných pacientů) a statisticky významně nejhorších výsledků
# dosáhli pacienti ze skup. 2 (průměrný obsah kys. listové o cca 26 jednotek
# nižší než průměrný obsah kys. listové v krvi všech testovaných pacientů).
# Obsah kys. listové v krvi pacientů ze skupiny 3
# odpovídá celkovému průměru. Všechny tři skupiny pacientů jsou navzájem dle
# obsahu kys. listové v krvi statisticky významně odlišné.

# ### Příklad 3.
# Na farmě jsou chována tři plemena králíků. Byl proveden pokus kralici.xls, jehož cílem bylo
# zjistit, zda i když chováme a vykrmujeme všechny králíky po stejnou dobu a za stejných podmínek,
# existuje statisticky významný (průkazný) rozdíl mezi plemeny v hmotnostech králíků. Ověřte.

kralici <- readxl::read_excel("data/testy_vicevyberove.xlsx", sheet = 2)
colnames(kralici) <- c("viden", "cesky", "kalif") # přejmenování sloupců
kralici

# převod do standardního datového formátu
kralici_s <- stack(kralici)
colnames(kralici_s) <- c("hodnoty", "skupina")
kralici_s <- na.omit(kralici_s)
head(kralici_s)

# Příklad 3: graficky zkontrolujeme rozdělení hmotností ve skupinách.
# Body označené krabicovým grafem jsou kandidáti k prověření, ne automaticky chybné hodnoty.
boxplot(kralici_s$hodnoty ~ kralici_s$skupina)

# Vypíšeme hodnoty označené krabicovým grafem, ale bez doložené chyby je neodstraňujeme.
pom <- boxplot(kralici_s$hodnoty ~ kralici_s$skupina, plot = FALSE)
pom$out

# Primární diagnostika i inference dále používají všechna původní pozorování.
par(mfrow = c(1, 1))
boxplot(kralici_s$hodnoty ~ kralici_s$skupina)

# Normalitu posoudíme v každém plemeni Shapirovým–Wilkovým testem a spolu s grafy.
# P-hodnoty vypíšeme bez předem zapsaného závěru; rozhodnutí vychází z aktuálního výstupu.
kralici_s %>%
  group_by(skupina) %>%
  summarise(norm_pval = shapiro.test(hodnoty)$p.value)

# Pro všechna pozorování určíme rozsah a směrodatnou odchylku každého plemene.
kralici_s %>%
  group_by(skupina) %>%
  summarize(
    len = sum(!is.na(hodnoty)),
    sd = sd(hodnoty, na.rm = TRUE)
  )

# Exploračně porovnáme skupinové rozptyly bez vyřazení označených hodnot.
s2 <- kralici_s %>%
  group_by(skupina) %>%
  summarize(var = sd(hodnoty, na.rm = TRUE)^2)
s2
max(s2$var) / min(s2$var)

# Při věrohodné normalitě testujeme shodu rozptylů Bartlettovým testem.
# Aktuální p-hodnotu interpretujeme společně s grafy; nezamítnutí shodu rozptylů nedokazuje.
bartlett.test(kralici_s$hodnoty ~ kralici_s$skupina)

# Diagnostika původních hodnot nepodporuje předpoklady klasické ANOVY.
# Pro obecnou otázku rozdílu mezi plemeny použijeme Kruskalův–Wallisův test všech pozorování.
# H0: rozdělení hmotností jsou ve všech plemenech shodná; HA: alespoň jedno se liší.
vysledky <- kruskal.test(kralici_s$hodnoty ~ kralici_s$skupina)
vysledky
# Bez podobného tvaru skupin vykládáme výsledek jako rozdíl rozdělení, nikoli pouze mediánů.

# Po zamítnutí globálního testu určíme rozdílné dvojice Dunnovým testem.
# Bonferroniho korekce omezuje chybu I. druhu v rodině tří párových srovnání.
rstatix::dunn_test(
  kralici_s, hodnoty ~ skupina, p.adjust.method = "bonferroni"
)

# Popíšeme všechna původní pozorování průměrem, mediánem a efektem průměru.
# U silně nesymetrické skupiny je průměr citlivý na extrémní hodnotu, proto uvádíme i medián.
prumer_vsech <- mean(kralici_s$hodnoty, na.rm = TRUE)
prumer_vsech

efekty <- kralici_s %>%
  group_by(skupina) %>%
  summarize(
    mean_skup = mean(hodnoty, na.rm = TRUE),
    median_skup = median(hodnoty, na.rm = TRUE)
  )
efekty$efekt_prumeru <- efekty$mean_skup - prumer_vsech
efekty %>% arrange(desc(efekt_prumeru))

# ### Příklad 4.
# Soutěž o nejlepší jakost výrobků obeslali čtyři výrobci A, B, C, D celkem 66 výrobky. Porota
# sestavila pořadí (uvedeno pouze pořadí výrobku od nejlepšího k nejhoršímu), jež je uvedené v
# souboru jakost.xls. Na základě uvedených údajů posuďte, zda původ výrobků má vliv na jeho jakost.

jakost_s <- readxl::read_excel("data/testy_vicevyberove.xlsx", sheet = 3)
colnames(jakost_s) <- c("poradi", "skupina") # přejmenování sloupců
head(jakost_s)
# data již jsou v standardním formátu

boxplot(jakost_s$poradi ~ jakost_s$skupina)

# Ověření normality nemá smysl provádět - z povahy jde o diskr. data-pořadí

# Informace potřebné pro nastavení zaokrouhlování
jakost_s %>%
  group_by(skupina) %>%
  summarize(
    len = length(poradi),
    sd = sd(poradi)
  )

# sd zaokrouhlujeme na 2 platné cifry
# sd a míry polohy zaokrouhlujeme na celá čísla

# U ordinálních pořadí popíšeme polohu a rozptýlení v každé skupině.
jakost_s %>%
  group_by(skupina) %>%
  summarize(
    n = n(), median = median(poradi),
    IQR = IQR(poradi), .groups = "drop"
  )

# Leveneův test zde není podmínkou Kruskalova–Wallisova testu.
# Rozdělení pořadí porovnáme graficky a globálním pořadovým testem níže.
boxplot(poradi ~ skupina, data = jakost_s, ylab = "Pořadí")

# Pořadí jsou ordinální data; porovnáváme jejich rozdělení mezi výrobci.
kruskal.test(poradi ~ skupina, data = jakost_s)

# Které dvojice výrobců se liší, posoudíme korigovanými párovými testy.
jakost_s %>% rstatix::dunn_test(poradi ~ skupina, p.adjust.method = "bonferroni")

# ### Příklad 5.
# Byl sledován vliv tří preparátů na srážlivost krve. Kromě jiných ukazatelů byl zjišťován tzv.
# trombinový čas. Údaje o 42 sledovaných osobách jsou zaznamenány v souboru trombin.xls. Závisí
# velikost trombinového času na tom, jaký byl použit preparát?

trombin_s <- readxl::read_excel("data/testy_vicevyberove.xlsx",
  sheet = 4, skip = 1
)
colnames(trombin_s) <- c("hodnoty", "skupina") # přejmenování sloupců

head(trombin_s)
# data jsou již ve standardním formátu

# Explorační porovnání skupin; označené body automaticky neodstraňujeme.
boxplot(hodnoty ~ skupina, data = trombin_s, ylab = "Trombinový čas")

# Popis tvaru rozdělení a velikostí skupin; grafy posuzujeme věcně
trombin_s %>%
  group_by(skupina) %>%
  summarize(
    n = n(), prumer = mean(hodnoty), median = median(hodnoty), sd = sd(hodnoty),
    q1 = quantile(hodnoty, .25), q3 = quantile(hodnoty, .75), .groups = "drop"
  )

# Informace potřebné pro nastavení zaokrouhlování

trombin_s %>%
  group_by(skupina) %>%
  summarize(len = length(hodnoty), stdev = sd(hodnoty))

# sd zaokrouhlujeme na 2 platné cifry
# sd a míry polohy zaokrouhlujeme na setiny (sjednocení napříč skupinami)

# Poměr výběrových rozptylů je pouze popisný údaj; neurčuje automaticky volbu testu.
trombin_s %>%
  group_by(skupina) %>%
  summarize(rozptyl = var(hodnoty), .groups = "drop")

# Leveneův test je doplňková kontrola homogenity rozptylů.
rstatix::levene_test(trombin_s, hodnoty ~ skupina)

# Příklad 5: globálně porovnáme rozdělení trombinového času mezi třemi preparáty.
# Kruskalův–Wallisův test používá původní hodnoty a testuje shodu skupinových rozdělení.
test_trombin <- kruskal.test(hodnoty ~ skupina, data = trombin_s)
test_trombin

# Příklad 5: podle p-hodnoty globálního testu rozhodneme, zda pokračovat párovými srovnáními.
# Je-li globální H0 zamítnuta, následující buňka provede jedinou Dunnovu analýzu s korekcí.
test_trombin$p.value

trombin_s %>% rstatix::dunn_test(hodnoty ~ skupina, p.adjust.method = "bonferroni")

# počítání efektů
library(dplyr)

# celkový průměr
median_vsech <- median(trombin_s$hodnoty)
median_vsech

# průměry ve skupinách
efekty <- trombin_s %>%
  group_by(skupina) %>%
  summarize(median_skup = median(hodnoty))

# efekty
efekty$efekt <- efekty$median_skup - median_vsech

# vypsat setřízené
efekty %>% arrange(desc(efekt))

# ### Příklad 6. (více skupin)
# Co se Sněhurka dostala k sedmi trpaslíkům vycítila příležitost nemalého výdělku. Trpaslíci
# Sněhurce v podstatě zobou z ruky a veškeré vydolované zlato jí ihned předávají. Sněhurce však ani
# toto úplně nestačí a má pocit, že by mohla z trpaslíků benefitovat více. Proto si začla
# zaznamenávat kolik kilogramů zlata denně od každého z trpaslíků obdrží (snehurka.xlsx). Ověřte,
# zda se trpaslíci liší v množství vytěženého zlata, pokud ano sestave homogenní skupiny z hlediska
# vytěženého zlata.

zlato <- readxl::read_excel("data/snehurka.xlsx")
head(zlato)
# data jsou ve standardním datovém formátu

boxplot(zlato$hodnota ~ zlato$typ)
# data neobsahují OP

# Příklad 6: popíšeme tvar rozdělení a množství zlata vytěženého jednotlivými trpaslíky.
# Souhrny počítáme z dat zlato podle proměnné typ; grafy a statistiky posuzujeme společně.
zlato %>%
  group_by(typ) %>%
  summarize(
    n = n(), prumer = mean(hodnota), median = median(hodnota), sd = sd(hodnota),
    q1 = quantile(hodnota, 0.25), q3 = quantile(hodnota, 0.75), .groups = "drop"
  )

# Příklad 6: doplňkově otestujeme shodu rozptylů množství zlata Bartlettovým testem.
# Test předpokládá normalitu v každé skupině; samotný krabicový graf ji nepotvrzuje.
bartlett.test(zlato$hodnota ~ zlato$typ)

# ANOVA
vysledky <- aov(zlato$hodnota ~ zlato$typ)
summary(vysledky)
# Zamítáme předpoklad o shodě
# -> existují stat. významné rozdíly ve středních hodnotách

# POST-HOC
res <- TukeyHSD(vysledky)[[1]]
res

# počítání efektů
library(dplyr)

# celkový průměr
prumer_vsech <- mean(zlato$hodnota)
prumer_vsech

# průměry ve skupinách
efekty <- zlato %>%
  group_by(typ) %>%
  summarize(mean_skup = mean(hodnota))

# efekty
efekty$efekt <- efekty$mean_skup - prumer_vsech

# vypsat setřízené
efekty_s <- efekty %>% arrange(desc(efekt))
efekty_s
