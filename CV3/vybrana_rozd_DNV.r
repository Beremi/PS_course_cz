# Generováno z CV3/vybrana_rozd_DNV.ipynb. Upravujte zdrojový notebook.


# # Cvičení 3 — Vybraná rozdělení diskrétní náhodné veličiny
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková

# ## Funkce pro práci s rozdělením
#
# | Prefix | Význam | Příklad |
# | --- | --- | --- |
# | `d` | Pravděpodobnost jednotlivé hodnoty $P(X=x)$ | `dbinom(x, size, prob)` |
# | `p` | Distribuční funkce $P(X\leq x)$ | `pbinom(x, size, prob)` |
# | `q` | Nejmenší hodnota $x$, pro kterou $F(x)\geq p$ | `qbinom(p, size, prob)` |
# | `r` | Generování náhodných hodnot | `rbinom(n, size, prob)` |
#
# Pro celočíselnou veličinu platí $P(X\geq k)=P(X>k-1)$; v R použijeme `p...(k - 1, ..., lower.tail
# = FALSE)`. Pro obecnou reálnou hranici nelze bez rozmyslu odečítat jedničku. Celý kurz používá
# stejnou konvenci $F(x)=P(X\leq x)$.

# ## Přehled rozdělení
# ### Binomické (Alternativní) rozdělení: $$X \sim Bi(n, π),X \sim A(π) = Bi(1, π)$$
# - počet úspěchů v $n$ Bernoulliho pokusech (případně pro jeden pokus v případě Alternativní)
# - každý pokus má šanci na úspěch $π$
#
# $$E(X) = n\pi, \quad D(X) = n\pi(1-\pi)$$
# Pokusy jsou nezávislé a pravděpodobnost úspěchu je v každém z nich stejná.

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

# Pravděpodobnostní funkce P(X = x)
x <- 10 # hodnota, pro níž hledáme p-stní funkci
n <- 21 # rozsah výběru
p <- 0.5 # pravděpodobnost úspěchu
dbinom(x, n, p)

# Kumulativní pravděpodobnostní funkce P(X <= x)
pbinom(x, n, p)

# Funkce podporují vektorové vstupy, tedy dají se jednoduše vykreslit

x <- 0:21 # minimálně 0, maximálně n má kladnou pravděpodobnost

# Pravděpodobnostní funkce
pravdepodobnosti <- dbinom(x, n, p)
plot(x, pravdepodobnosti)
grid()

# Kumulativní pravděpodobnostní funkce
distribucni_hodnoty <- pbinom(x, n, p)
plot(x, distribucni_hodnoty)
grid()

# ### Hypergeometrické rozdělení: $$X \sim H(N, M, n)$$
# - počet úspěchů v $n$ závislých pokusech
#     - závislost typu: $N$ objektů, z toho $M$ objektů se zadanou vlastností a výběr velikosti $n$
#     - **při výběru nevracíme zpět - pravděpodobnost výběru objektu s danou vlastností se mění s
# každým dalším vybraným objektem**
# - **R funkce bere jako parametry** ***hyper(k, M, N - M, n)***
#     - k je počet úspěchů pro které počítáme pravděpodobnost,
#     - M je počet objektů se zadanou vlastností,
#     - N-M je počet objektů bez zadané vlastnosti,
#     - n je celková velikost výběru.

# Pravděpodobnostní funkce P(X = x)
x <- 3 # hodnota, pro níž hledáme p-stní funkci
N <- 20 # celkový počet objektů
M <- 5 # z toho se zadanou vlastností
n <- 10 # velikost výběru
dhyper(x, M, N - M, n)

# Kumulativní pravděpodobnostní funkce P(X <= x)
phyper(x, M, N - M, n)

# opět si můžeme vykreslit

# Pravděpodobnostní funkce
x <- 0:5 # minimálně 0, maximálně n nebo M má kladnou pravd.
pravdepodobnosti <- dhyper(x, M, N - M, n)
plot(x, pravdepodobnosti)
grid()

# Kumulativní pravděpodobnostní funkce
distribucni_hodnoty <- phyper(x, M, N - M, n)
plot(x, distribucni_hodnoty)
grid()

# ### Negativně binomické a geometrické rozdělení
#
# Provádíme nezávislé pokusy se stejnou pravděpodobností úspěchu $\pi$. Označme $T$ celkový počet
# pokusů do $k$-tého úspěchu včetně a $K=T-k$ počet neúspěchů před ním. Pro $k=1$ jde o geometrické
# rozdělení.
#
# Funkce `dnbinom`, `pnbinom` a `qnbinom` v R pracují s $K$. Proto pravděpodobnost $P(T=t)$ počítáme
# jako `dnbinom(t - k, size = k, prob = pi)`; ke kvantilu `qnbinom(...)` přičteme $k$.
#
# $$E(T)=\frac{k}{\pi},\qquad D(T)=\frac{k(1-\pi)}{\pi^2}.$$

# Pravděpodobnostní funkce P(X = x)
x <- 15 # počet pokusů pro který hledáme pravd. fci
k <- 5 # požadovaný počet úspěchů
p <- 0.3 # pravd. jednotlivých pokusů
# pozor první argument musí být počet neúspěchů
dnbinom(x - k, k, p)

# Kumulativní pravděpodobnostní funkce P(X <= x)
pnbinom(x - k, k, p)

# vykreslíme si pravděpodobnostní funkci
x <- 0:40 # minimálně k, maximum neomezeno
pravdepodobnosti <- dnbinom(x - k, k, p)
plot(x, pravdepodobnosti)
grid()
# hodnoty 0,1,2,3,4 mají P(x)=0

# vykreslíme si Kumulativní pravděpodobnostní funkci
distribucni_hodnoty <- pnbinom(x - k, k, p)
plot(x, distribucni_hodnoty)
grid()

# ### Poissonovo rozdělení: $$X \sim Po(\lambda t)$$
# - počet událostí v Poissonově procesu v uzavřené oblasti (v čase, na ploše, v objemu)
# - s hustotou výskytu $λ$
# - v čase/ploše/objemu velikosti $t$
#
# $$E(X) = \lambda t, \quad D(X) = \lambda t$$

# Pravděpodobnostní funkce P(X = x)
x <- 9 # počet pokusů pro který hledáme pravd. fci
lambda <- 5 # hustota výskytu
t <- 2 # délka sledovaného intervalu
lt <- lambda * t
dpois(x, lt)

# Kumulativní pravděpodobnostní funkce P(X <= x)
ppois(x, lt)

# vykreslíme si pravděpodobnostní funkci
x <- 0:25 # minimálně 0, maximum neomezeno
pravdepodobnosti <- dpois(x, lt)
plot(x, pravdepodobnosti)
grid()

# vykreslíme si Kumulativní pravděpodobnostní funkci
distribucni_hodnoty <- ppois(x, lt)
plot(x, distribucni_hodnoty)
grid()

# ## Volba rozdělení a výpočet událostí
#
# Binomické rozdělení použijeme pro počet úspěchů v pevném počtu nezávislých pokusů se stejnou
# pravděpodobností $\pi$:
# $$
# P(X=x)=\binom nx\pi^x(1-\pi)^{n-x},\qquad x=0,\ldots,n.
# $$
# Při výběru bez vracení z $N$ objektů, z nichž $M$ má sledovanou vlastnost, použijeme
# hypergeometrické rozdělení
# $$
# P(X=x)=\frac{\binom Mx\binom{N-M}{n-x}}{\binom Nn}.
# $$
# V R proto argumenty `dhyper()` a `phyper()` zapisujeme jako počet sledovaných objektů, počet
# ostatních objektů a velikost výběru.
#
# Poissonovo rozdělení modeluje počet událostí v oblasti při konstantní intenzitě a nezávislých
# přírůstcích. Pro parametr $\mu=\lambda t$ platí
# $$
# P(X=x)=e^{-\mu}\frac{\mu^x}{x!},\qquad x=0,1,\ldots.
# $$
# Negativně binomické rozdělení v konvenci R počítá neúspěchy $K$ před $k$-tým úspěchem:
# $$
# P(K=j)=\binom{j+k-1}{j}\pi^k(1-\pi)^j.
# $$
# Chceme-li celkový počet pokusů $T$, použijeme vztah $T=K+k$.
#
# Jednotlivou hmotnost počítají funkce s prefixem `d`, kumulativní pravděpodobnost funkce s prefixem
# `p`. Pro podmíněnou pravděpodobnost vydělíme pravděpodobnost průniku pravděpodobností podmínky.
# Modus konečného rozdělení najdeme porovnáním všech hmotností. Kvantil s prefixem `q` vrací
# nejmenší celočíselnou hodnotu s distribuční funkcí alespoň na zadané hladině; při hledání
# minimálního počtu pokusů proto ověříme také předchozí celé číslo.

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
# | `grid()` | bez argumentů | Přidáme pomocnou mřížku pro odečítání hodnot z grafu. |
# | `dbinom()` | `x`, `size` (počet pokusů), `prob` (pravděpodobnost úspěchu) | Vypočteme P(X=x) pro
# počet úspěchů v pevném počtu nezávislých pokusů. |
# | `pbinom()` | `q`, `size` (počet pokusů), `prob` (pravděpodobnost úspěchu), `lower.tail` (levý /
# pravý chvost) | Vypočteme P(X≤q) nebo pravý chvost binomického rozdělení. |
# | `qbinom()` | `p`, `size` (počet pokusů), `prob` (pravděpodobnost úspěchu) | Najdeme nejmenší
# binomický kvantil s kumulativní pravděpodobností alespoň p. |
# | `dhyper()` | `x`, `m` (počet prvků sledovaného druhu), `n` (počet ostatních prvků), `k` (rozsah
# výběru) | Vypočteme pravděpodobnost počtu vybraných prvků daného druhu při výběru bez vracení. |
# | `phyper()` | `q`, `m` (počet prvků sledovaného druhu), `n` (počet ostatních prvků), `k` (rozsah
# výběru), `lower.tail` (levý / pravý chvost) | Vypočteme kumulativní pravděpodobnost nebo pravý
# chvost hypergeometrického rozdělení. |
# | `dnbinom()` | `x`, `size` (počet požadovaných úspěchů), `prob` (pravděpodobnost úspěchu) |
# Vypočteme pravděpodobnost počtu neúspěchů před dosažením zadaného počtu úspěchů. |
# | `pnbinom()` | `q`, `size` (počet požadovaných úspěchů), `prob` (pravděpodobnost úspěchu),
# `lower.tail` (levý / pravý chvost) | Vypočteme kumulativní pravděpodobnost počtu neúspěchů před
# posledním úspěchem. |
# | `qnbinom()` | `p`, `size` (počet požadovaných úspěchů), `prob` (pravděpodobnost úspěchu) |
# Určíme kvantil počtu neúspěchů; k počtu všech pokusů přičteme počet úspěchů. |
# | `dpois()` | `x`, `lambda` (průměrný počet událostí) | Vypočteme pravděpodobnost konkrétního
# počtu událostí v Poissonově modelu. |
# | `ppois()` | `q`, `lambda` (průměrný počet událostí), `lower.tail` (levý / pravý chvost) |
# Vypočteme kumulativní pravděpodobnost nebo pravý chvost počtu událostí. |
# | `rbinom()` | `n`, `size` (počet pokusů), `prob` (pravděpodobnost úspěchu) | Vygenerujeme náhodné
# počty úspěchů při zadaném počtu nezávislých pokusů. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv3).
#
# V binomických modelech předpokládáme nezávislost a stálou pravděpodobnost; v Poissonových modelech
# stálou intenzitu a nezávislé počty v disjunktních intervalech.

# ### 1. Sociologický průzkum
#
# Ve městě žije 150 000 obyvatel, z toho 250 v určité ulici. Náhodně bez vracení vybereme 300 osob.
# Jaká je pravděpodobnost alespoň dvou osob z této ulice?
#
# **Postup řešení.** Výběr z konečné populace bez vracení vede k hypergeometrickému rozdělení.

phyper(1, m = 250, n = 150000 - 250, k = 300, lower.tail = FALSE)

# ### 2. Výbojky
#
# V kanceláři jsou čtyři výbojky. Každá se během roku porouchá nezávisle s pravděpodobností 0,02.
#
# - **a)** Určete pravděpodobnostní a distribuční funkci počtu poruch.
#
# - **b)** Určete pravděpodobnost právě dvou poruch.
#
# - **c)** Totéž za podmínky alespoň jedné poruchy.
#
# - **d)** Určete střední hodnotu, směrodatnou odchylku a modus.
#
# **Postup řešení.** Počet poruch má binomické rozdělení s n = 4 a p = 0,02.

# a) Zadání: určete a vykreslete pravděpodobnostní a distribuční funkci počtu poruch.
# Řešení: Počet poruch má binomické rozdělení se čtyřmi nezávislými pokusy.
x <- 0:4
pravdepodobnosti <- dbinom(x, 4, 0.02)
data.frame(x, pravdepodobnosti, distribucni_funkce = pbinom(x, 4, 0.02))
par(bg = "white")
plot(x, pravdepodobnosti, type = "h", xlab = "Počet poruch", ylab = "p(x)")
plot(stepfun(x, c(0, cumsum(pravdepodobnosti))), main = "Distribuční funkce", ylab = "F(x)")

# b) Zadání: určete pravděpodobnost právě dvou poruch.
# Řešení: Vyhodnotíme binomickou pravděpodobnost v hodnotě 2.
pravdepodobnost_dve <- dbinom(2, 4, 0.02)
pravdepodobnost_dve

# c) Zadání: určete pravděpodobnost právě dvou poruch za podmínky alespoň jedné.
# Řešení: Podmíněnou pravděpodobnost získáme podílem, protože dvě poruchy implikují alespoň jednu.
pravdepodobnost_dve / pbinom(0, 4, 0.02, lower.tail = FALSE)

# d) Zadání: určete střední hodnotu, směrodatnou odchylku a modus.
# Řešení: Použijeme charakteristiky binomického rozdělení a maximum jeho hmotnosti.
c(stredni_hodnota = 4 * 0.02, smerodatna_odchylka = sqrt(4 * 0.02 * 0.98))
x[pravdepodobnosti == max(pravdepodobnosti)]

# ### 3. Dobrovolníci pro výzkum
#
# Potřebujeme pět párů očekávajících první dítě. Každý vhodný oslovený pár souhlasí nezávisle s
# pravděpodobností 0,2. S jakou pravděpodobností oslovíme více než 15 párů, než získáme pět
# souhlasů?
#
# **Postup řešení.** Celkový počet pokusů je počet neúspěchů vracený R plus pět.

pnbinom(15 - 5, size = 5, prob = 0.2, lower.tail = FALSE)

# ### 4. Dopravní intenzita
#
# Při průměrné intenzitě 300 vozidel za hodinu určete v Poissonově modelu pravděpodobnost více než
# šesti vozidel za jednu minutu.
#
# **Postup řešení.** Intenzitu přepočítáme na minutu.

ppois(6, lambda = 300 / 60, lower.tail = FALSE)

# ### 5. Poruchy radioaparatury
#
# Za 10 000 hodin provozu se průměrně vymění deset součástek. Určete v Poissonově modelu
# pravděpodobnost alespoň jedné poruchy během 100 hodin.
#
# **Postup řešení.** Poissonův parametr pro 100 hodin je 0,1.

ppois(0, lambda = 10 / 10000 * 100, lower.tail = FALSE)

# ### 6. Řidičský průkaz
#
# V modelu zadání řidič každý pracovní den nezávisle obdrží s pravděpodobností 0,05 pokutu a tři
# body. Průkaz ztratí po dosažení 12 bodů.
#
# - **a)** Jaká je pravděpodobnost ztráty během 60 pracovních dní?
#
# - **b)** Po kolika dnech bude pravděpodobnost, že průkaz stále má, menší než 0,01?
#
# **Postup řešení.** Ztráta nastane při čtvrté pokutě. V bodě
#
# - **b)** hledáme nejmenší n s P(Bi(n, 0,05) ≤ 3) < 0,01.

# a) Zadání: určete pravděpodobnost ztráty průkazu během 60 dní.
# Řešení: Ztráta nastane při nejméně čtyřech pokutách, proto použijeme pravý binomický ocas.
pbinom(3, size = 60, prob = 0.05, lower.tail = FALSE)

# b) Zadání: určete první den, kdy pravděpodobnost držení průkazu klesne pod 0,01.
# Řešení: Kvantilem času do čtvrté pokuty najdeme kandidáta a ověříme ostrou mez i minimalitu.
pocet_dni <- qnbinom(0.99, size = 4, prob = 0.05) + 4
pbinom(3, size = c(pocet_dni - 1, pocet_dni), prob = 0.05)
pocet_dni

# ### 7. Pracovní agentura
#
# Agentura potřebuje obsadit čtyři místa. Každý uchazeč uspěje nezávisle s pravděpodobností 0,25.
#
# - **a)** Kolik uchazečů nejméně osloví, aby pravděpodobnost alespoň čtyř úspěchů byla nejméně 0,9?
#
# - **b)** Jaká je pravděpodobnost, že mezi deseti uchazeči neuspěje nikdo?
#
# **Postup řešení.** Kvantilem negativně binomického rozdělení určíme počet neúspěchů, poté přičteme
# čtyři úspěchy.

# a) Zadání: určete nejmenší počet uchazečů pro alespoň čtyři úspěchy s pravděpodobností 0,9.
# Řešení: Kvantilem počtu neúspěchů do čtvrtého úspěchu získáme počet oslovených a ověříme sousední hodnoty.
pocet_uchazecu <- qnbinom(0.9, size = 4, prob = 0.25) + 4
pocet_uchazecu
pbinom(3, c(pocet_uchazecu - 1, pocet_uchazecu), 0.25, lower.tail = FALSE)

# b) Zadání: určete pravděpodobnost, že z deseti uchazečů neuspěje nikdo.
# Řešení: Vyhodnotíme binomickou hmotnost pro nula úspěchů.
dbinom(0, size = 10, prob = 0.25)

# ### 8. Online poradenství
#
# Poradenství využijí průměrně dva zákazníci za půl hodiny. V Poissonově modelu určete
#
# - **a)** pravděpodobnost nulové návštěvy během hodiny,
#
# - **b)** střední hodnotu, rozptyl a směrodatnou odchylku počtu zákazníků za směnu 8:00–16:00.
#
# **Postup řešení.** Hodinový parametr je 4, za osmihodinovou směnu 32.

# a) Zadání: určete pravděpodobnost nulové návštěvy během hodiny.
# Řešení: Dva zákazníci za půlhodinu dávají Poissonův parametr 4 za hodinu.
dpois(0, lambda = 4)

# b) Zadání: určete charakteristiky počtu zákazníků za osmihodinovou směnu.
# Řešení: Parametr za osm hodin je 32 a u Poissonova rozdělení se rovná střední hodnotě i rozptylu.
c(stredni_hodnota = 32, rozptyl = 32, smerodatna_odchylka = sqrt(32))

#
# ## Původní ze sbírky
#
# ### Příklad 1.
# Bridž se hraje s 52 bridžovými kartami, které se rozdají mezi 4 hráče. Vždy 2 hráči hrají spolu.
# Při rozdávání (13 karet) jste dostali do rukou 2 esa. Jaká je pravděpodobnost, že váš partner bude
# mít zbývající dvě esa?
# Předpokládáme rovnoměrné náhodné rozdání.

# X ... počet es mezi 13 kartami
# X ~ H(N = 39, M = 2, n = 13)
# P(X = 2)
M <- 2
N <- 39 # 52-13
n <- 13
# výpočet
dhyper(2, M, N - M, n) # což je dhyper(2,2,37,13)

# ### Příklad 2.
# Pokusy se zjistilo, že radioaktivní látka vyzařuje během 7,5 s průměrně 3,87 α-částice. Určete
# pravděpodobnost toho, že za 1 sekundu vyzáří tato látka alespoň jednu α-částici.

# X ... počet vyzářených alfa částic během 1 s
# X ~ Po(lt = 3.87/7.5)

lambda <- 3.87 / 7.5 # četnost výskytu
t <- 1 # za 1 sekundu
lt <- lambda * t # parametr Poissonova rozdělení

# P(X >= 1) = 1 - P(X < 1) = 1 - (P(X <= 1) - P(X = 1))
ppois(0, lt, lower.tail = FALSE)

# ### Příklad 3.
# Kamarád vás pošle do sklepa, abyste donesl(a) 4 lahvová piva - z toho dvě desítky a dvě dvanáctky.
# Nevíte, kde rozsvítit, proto vezmete z basy poslepu 4 láhve. S jakou pravděpodobností jste
# vyhověl(a), víte-li, že v base bylo celkem 10 desítek a 6 dvanáctek?

# X ... počet 10°piv mezi 4 vybranými
# X ~ H(N = 16, M = 10, n = 4)

x <- 2
N <- 16
M <- 10
n <- 4

# P(X = 2)
dhyper(x, M, N - M, n)

# ### Příklad 4.
# V jednom mililitru určitého dokonale rozmíchaného roztoku se v průměru nachází 15 určitých
# mikroorganismů. Určete pravděpodobnost, že při náhodném výběru vzorku o objemu 1/2 mililitru bude
# ve zkumavce méně než 5 těchto mikroorganismů.

# X ... počet mikroorganismů v 0.5 ml roztoku
# X ~ Po(lt = 15/2)

lambda <- 15
t <- 1 / 2
lt <- lambda * t # parametr Poissonova rozd.

# P(X < 5) = P(X <= 5) - P(X = 5)
ppois(4, lt)

# ### Příklad 5.
# Na stůl vysypeme 15 mincí. Jaká je pravděpodobnost, že počet mincí ležících lícem nahoře, je od 8
# do 15?
# Mince považujeme za spravedlivé a jejich výsledky za nezávislé.

# X ... počet mincí, které padnou lícem nahoru z celkového množství 15 mincí
# X ~ Bi(n = 15, p = 0.5)

n <- 15
p <- 0.5

# P(8 <= X <= 15) = P(X <= 15) - P(X < 8) = P(X <= 15) - (P(X <= 8) - P(X = 8))
pbinom(7, n, p, lower.tail = FALSE)

# ### Příklad 6.
# Pravděpodobnost, že se dovoláme do studia rozhlasové stanice, která právě vyhlásila telefonickou
# soutěž je 0,08. Jaká je pravděpodobnost, že se dovoláme nejvýše na 4. pokus?
# Pokusy modelujeme jako nezávislé se stálou pravděpodobností úspěchu.

# X ... počet pokusů než se dovoláme do rozhlasového studia
# X ~ NB(k = 1,p = 0.08) nebo G(0.08)

x <- 4
k <- 1
p <- 0.08

# P(X <= 4)
pnbinom(x - k, k, p)

# ### Příklad 7.
# V továrně se vyrobí denně 10 % vadných součástek. Jaká je pravděpodobnost, že vybereme-li třicet
# součástek z denní produkce, tak nejméně dvě budou vadné?
# Použijeme model nezávislých vad se stejnou pravděpodobností. U výběru bez vracení z malé konečné
# zásilky by byl vhodný hypergeometrický model.

# X ... počet vadných součástek ze 30 vybraných
# X ~ Bi(n = 30, p = 0.1)

n <- 30
p <- 0.1

# P(X >= 2) = 1 - P(X < 2) = 1 - (P(X <= 2) - P(X = 2))
pbinom(1, n, p, lower.tail = FALSE)

# ### Příklad 8.
# Ve skladu je 200 součástek. 10 % z nich je vadných. Jaká je pravděpodobnost, že vybereme-li ze
# skladu třicet součástek, tak nejméně dvě budou vadné?

# X ... počet vadných součástek ze 30 vybraných z 200
# X ~ H(N = 200, M = 20, n = 30)

N <- 200
M <- 20
n <- 30

# P(X >= 2) = 1 - P(X < 2) = 1 - (P(X <= 2) - P(X = 2))
phyper(1, M, N - M, n, lower.tail = FALSE)

# ### Příklad 9.
# V určité firmě bylo zjištěno, že na 33 % počítačů je nainstalován nějaký nelegální software.
# Určete pravděpodobnostní a distribuční funkci počtu počítačů s nelegálním softwarem mezi třemi
# kontrolovanými počítači.

# X ... počet počítačů s nelegálním softwarem ze 3 kontrolovaných
# X ~ Bi(n = 3,p = 0.33)

n <- 3
p <- 0.33

# pravděpodobnostní funkce
x <- 0:3 # všechny možné realizace NV X
pravdepodobnosti <- dbinom(x, n, p) # hodnoty pravděpodobnostní funkce pro x

distribucni_hodnoty <- pbinom(x, n, p)

x
pravdepodobnosti

x
distribucni_hodnoty

# ### Příklad 10.
# Sportka je loterijní hra, v níž sázející tipuje šest čísel ze čtyřiceti devíti, která očekává, že
# padnou při budoucím slosování. K účasti ve hře je nutné zvolit alespoň jednu kombinaci 6 čísel
# (vždy 6 čísel na jeden sloupec) a pomocí křížků tato čísla označit na sázence společnosti Sazka
# a.s. do sloupců, počínaje sloupcem prvním. Sázející vyhrává v případě, že uhodne alespoň tři čísla
# z tažené šestice čísel.
#
# **a)** Jaká je pravděpodobnost, že soutěžící vyhraje v  jednom sloupci.
# Jde o zjednodušený početní model se zadaným pravidlem výhry. V bodech b)–f) předpokládáme
# nezávislé pokusy se stejnou pravděpodobností výhry (např. nezávislá slosování). Pevně vybrané
# různé sloupce v jednom slosování obecně nezávislé nejsou.

# a) Zadání: určete pravděpodobnost výhry v jednom sloupci.
# Řešení: Počet shod má hypergeometrické rozdělení a výhra znamená alespoň tři shody.
# Y ... počet uhádnutých čísel v 6 tažených ze 49
# Y ~ H(N = 49, M = 6, n = 6)

N <- 49
M <- 6
n <- 6

# P-st uhádnutí alespoň 3 čísel v jednom sloupci
# P(Y >= 3) = 1 - P(Y < 3) = 1 - (P(Y <= 3) - P(Y = 3))
pravdepodobnost_vyhry <- phyper(2, M, N - M, n, lower.tail = FALSE)
pravdepodobnost_vyhry

# **b)** Jaká je pravděpodobnost, že proto, aby sázející vyhrál, bude muset vyplnit právě tři
# sloupce.

# b) Zadání: určete pravděpodobnost výhry právě ve třetím nezávislém pokusu.
# Řešení: Čas do první výhry modelujeme geometrickým rozdělením v konvenci R.
# X … počet sloupců, které bude muset sázející vyplnit, aby vyhrál
# X ~ NB(k = 1, p = pravdepodobnost_vyhry)

# b) P(X = 3)
k <- 1
p <- pravdepodobnost_vyhry

dnbinom(3 - k, k, pravdepodobnost_vyhry)

# **c)** Jaká je pravděpodobnost, že proto, aby sázející vyhrál, bude muset vyplnit alespoň 5
# sloupců.

# c) Zadání: určete pravděpodobnost potřeby alespoň pěti pokusů.
# Řešení: Použijeme pravý ocas doby do první výhry.
# c) P(X >= 5) = 1 - P(X < 5) = 1 - (P(X <= 5) - P(X = 5))

pnbinom(4 - k, k, pravdepodobnost_vyhry, lower.tail = FALSE)

# **d)** Jaká je pravděpodobnost, že proto, aby sázející vyhrál, bude muset vyplnit méně než 10
# sloupců.

# d) Zadání: určete pravděpodobnost potřeby méně než deseti pokusů.
# Řešení: Kumulujeme geometrické rozdělení nejvýše do devátého pokusu.
# d) P(X < 10) = P(X <= 10) - P(X = 10)
pnbinom(9 - k, k, pravdepodobnost_vyhry)

# **e)** Jaká je pravděpodobnost, že proto, aby sázející vyhrál, bude muset vyplnit více než 5 a
# nejvýše 10 sloupců?

# e) Zadání: určete pravděpodobnost více než pěti a nejvýše deseti pokusů.
# Řešení: Odečteme dvě kumulativní pravděpodobnosti se správnými mezemi.
# P(5 < X <= 10) = P(X <= 10) - P(X <= 5)
pnbinom(10 - k, k, pravdepodobnost_vyhry) - pnbinom(5 - k, k, pravdepodobnost_vyhry)

# **f)** Jaký je průměrný počet sloupců které musí hráč vyplnit dokud nevyhraje?

# f) Zadání: určete průměrný počet pokusů do první výhry.
# Řešení: Střední hodnota geometrického času včetně úspěšného pokusu je převrácená pravděpodobnost výhry.
# X ~ NB(k = 1, p = pravdepodobnost_vyhry)
# chceme spočítat E(X)
# podle vzorce E(X) = k/pi
1 / pravdepodobnost_vyhry

# ### Příklad 11.
# Pravděpodobnost, že hodíme 6 na 6stěnné kostce je 1/6. Hážeme tak dlouho, než hodíme šestku
# desetkrát.
#
# **a)** Jaká je střední hodnota počtu hodů.

# a) Zadání: určete střední počet hodů do desáté šestky.
# Řešení: Použijeme střední hodnotu celkového počtu pokusů do desátého úspěchu.
# X … hodů kostkou než hodíme 10 šestek
# X ~ NB(k = 10, p = 1/6)

k <- 10
p <- 1 / 6

stredni_hodnota <- k / p
stredni_hodnota

# **b)**
# S kolika hody nejméně musíme počítat, pokud chceme, aby pravděpodobnost, že se nám podaří naházet
# 10 šestek, byla alespoň 70%.

# b) Zadání: určete nejmenší počet hodů pro alespoň 70% šanci deseti šestek.
# Řešení: Ke kvantilu počtu neúspěchů přičteme deset úspěšných hodů.
# P(X <= k) >= 0.7
qnbinom(0.7, k, p) + k
