# Generováno z CV1/kombinatorika.ipynb. Upravujte zdrojový notebook.


# # Cvičení 1 — Kombinatorika
#
# Michal Béreš, Martina Litschmannová, Adéla Vrtková
#
# Rozlišíme, zda záleží na pořadí a zda se prvky mohou opakovat. Pro počty výběrů použijeme
# faktoriál, mocniny a kombinační čísla.

# ## Přehled výběrů
#
# | Záleží na pořadí? | Opakování | Typ výběru |
# | --- | --- | --- |
# | Ano | Ne | Variace bez opakování; při výběru všech prvků permutace |
# | Ano | Ano | Variace s opakováním |
# | Ano | Předem dané počty shodných prvků | Permutace s opakováním |
# | Ne | Ne | Kombinace bez opakování |
# | Ne | Ano | Kombinace s opakováním |
#
# V následujících vzorcích jsou $n$ a $k$ nezáporná celá čísla. Pro výběry bez opakování platí
# $k\leq n$; kombinace s opakováním předpokládají $n\geq1$.

# ## Variace
#
# $V(n,k)$ - variace bez opakování
# - $n$ je celkový počet entit
# - $k$ je velikost výběru
#
# $$V(n,k) = \frac{n!}{(n-k)!}$$
#
# Příklad: Kolika způsoby může dopadnout závod (zlatá, stříbrná, bronzová medaile), soutěží-li 10
# běžců?

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

# Funkce přijímá počet dostupných prvků n a velikost výběru k.
variace <- function(n, k) {
  factorial(n) / factorial(n - k)
}

# řešení příkladu:
variace(10, 3)

# ## Permutace
#
# Jedná se o speciální případ variace, kdy $n=k$.
#
# $P(n)=V(n,n)$ - permutace
# - $n$ je celkový počet entit a zároveň velikost výběru
#
# $$P(n) = n!$$
#
# Příklad: Kolika způsoby si může 5 lidí sednout do řady mající 5 míst?

permutace <- function(n) {
  return(factorial(n))
}

# řešení příkladu:
permutace(5)

# ## Variace s opakováním
#
# $V^*(n,k)$ - variace s opakováním
# - $n$ je celkový počet entit
# - $k$ je velikost výběru
#
# $$V^*(n,k) = n^k$$
#
# Příklad: Kolik různých kódů o délce 4 znaků lze vytvořit z písmen A, B, C?

variace_opak <- function(n, k) {
  return(n^k)
}

# řešení příkladu:
variace_opak(3, 4)

# ## Permutace s opakováním
#
# $P^*(n_1,n_2,n_3,....,n_k)$ - permutace s opakováním
# - $n_1,..., n_k$ počty jednotlivých druhů prvků; celkem $n = n_1 + \cdots + n_k$
#
# $$P^*(n_1,n_2,n_3,....,n_k) = \frac{n!}{n_1! \cdot n_2! \cdot n_3! \cdot ... \cdot n_k!}$$
#
# Příklad: Kolik různých slov lze vytvořit jako anagram z písmen slova "AUTOMAT"?

permutace_opak <- function(pocty) {
  factorial(sum(pocty)) / prod(factorial(pocty))
}

# řešení příkladu:

# A 2x, U 1x, T 2x, O 1x, M 1x
pocty <- c(2, 1, 2, 1, 1) # vektor počtů unikátních entit

permutace_opak(pocty)

# ## Kombinace
#
# $C(n,k)$ - kombinace = tedy variace, kde nezáleží na pořadí
# - $n$ je celkový počet entit
# - $k$ je velikost výběru
#
# $$C(n,k) =  \frac{V(n,k)}{k!} =  \frac{n!}{k!(n-k)!}$$
#
# Příklad: Kolika způsoby můžeme vybrat 3 lidi z 10?

kombinace <- function(n, k) {
  return(choose(n, k)) # funkce pro kombinace už existuje v Rku a jmenuje se choose
}

# řešení příkladu:
kombinace(10, 3)

#
# ## Kombinace s opakováním
#
# $C^*(n,k)$ – kombinace s opakováním
# - $n$ je počet různých skupin
# - $k$ je velikost výběru
#
# Vzorec pro **kombinace s opakováním** lze odvodit pomocí **uspořádání výběru**, a to tak, že místo
# výběru konkrétních prvků se zaměříme na **rozdělení $k$ objektů** do **$n$ skupin**.
#
# Například výběry (s opakováním, kde nezáleží na pořadí) 6 písmen ze {X, Y, Z} lze reprezentovat
# jako:
#
# ```
# XX|Y|ZZZ → (2,1,3)
# X|Y|ZZZZ → (1,1,4)
# |Y|ZZZZZ → (0,1,5)
# ||ZZZZZZ → (0,0,6)
# ```
#
# - Počet separátorů je počet skupin minus 1, tedy $n-1$.
# - Dále máme $k$ vybraných objektů, což znamená, že celkově máme $(k + n - 1)$ pozic, z nichž
# vybíráme $(n-1)$ pro separátory.
# - Protože při výběru pozic pro separátory nezáleží na pořadí, počet možností je dán kombinačním
# číslem $C(n+k-1,n-1)$.
# - A protože kombinační čísla jsou symetrická vzhledem k velikosti výběru, platí $C(n,k) =
# C(n,n-k)$.
#
# Tedy:
#
# $$C^*(n,k) = C(n+k-1,n-1) = C(n+k-1,k) = \frac{(n+k-1)!}{k!(n-1)!}$$
#
# ### Příklad
# Kolik různých nákupů můžeme udělat v obchodě, kde nabízejí 5 různých druhů zboží, pokud chceme
# koupit 7 kusů zboží? (Předpokládáme neomezené množství zboží.)

kombinace_opak <- function(n, k) {
  kombinace(n + k - 1, k)
}

# řešení příkladu:
kombinace_opak(5, 7)

# ## Skládání početních kroků
#
# Vzorce výše řeší jeden typ výběru. Ve slovní úloze nejprve pojmenujeme jednotlivé volby a až potom
# je skládáme. Následují-li po sobě volby s $a_1,\ldots,a_r$ možnostmi, má celý postup $a_1\cdots
# a_r$ možností. Navzájem se vylučující případy naopak sčítáme. Počet možností splňujících podmínku
# „alespoň jedna“ bývá nejjednodušší získat jako počet všech možností minus počet možností bez
# požadované vlastnosti.
#
# U neoznačených skupin musíme odstranit vícenásobné započtení. Jestliže se každé rozdělení objeví
# ve všech pořadích $r$ skupin, vydělíme hodnotou $r!$, v kódu `permutace(r)`. Zákaz prázdných
# skupin řešíme inkluzí a exkluzí: od všech přiřazení odečteme případy s prázdnou skupinou a
# opravíme překryvy. Omezenou zásobu nelze obecně řešit neomezenými kombinacemi s opakováním; smíme
# je použít jen tehdy, když omezení není aktivní, nebo když přesně odečteme všechny zakázané
# případy.
#
# Pro pravděpodobnost v konečném prostoru stejně pravděpodobných výsledků vydělíme počet příznivých
# možností počtem všech možností. Tento krok používá stejné funkce `kombinace`, `variace` a
# `permutace`, ale navíc vyžaduje ověření stejné pravděpodobnosti všech počítaných výsledků.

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
# | `factorial()` | `x` | Spočteme faktoriál; používáme jej také uvnitř vlastních kombinatorických
# funkcí. |
# | `choose()` | `n`, `k` | Spočteme kombinační číslo; v kombinatorických řešeních jej zastupuje
# funkce `kombinace()`. |
# | `variace()` | `n`, `k` | Spočteme uspořádané výběry bez opakování; `n` je počet prvků, `k` délka
# výběru. |
# | `variace_opak()` | `n`, `k` | Spočteme uspořádané výběry s opakováním jako mocninu n^k. |
# | `permutace()` | `n` | Spočteme všechna pořadí `n` různých prvků. |
# | `permutace_opak()` | `pocty` | Spočteme pořadí při opakování prvků; `pocty` udává četnosti
# jejich druhů. |
# | `kombinace()` | `n`, `k` | Spočteme výběry bez pořadí a bez opakování. |
# | `kombinace_opak()` | `n`, `k` | Spočteme výběry bez pořadí s opakováním druhů. |
# | `return()` | `value` | Vrátíme výsledek z vlastní funkce. |
# | `prod()`, `sum()` | `…` | Sečteme (`sum`) nebo vynásobíme (`prod`) hodnoty, například
# pravděpodobnosti. |
# | `par()` | `bg` | Nastavíme vzhled základních grafů, zejména bílé pozadí a rozložení panelů. |
# | `pdf.options()` | `bg` | Nastavíme bílé pozadí nových grafických zařízení používaných
# notebookem. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv1).
#

# ### Košile a kravaty
#
# Manažer má čtyři košile a sedm kravat. Kolik různých dvojic košile a kravaty může zvolit?
#
# **Postup řešení.** Každou košili spojíme s každou kravatou.

4 * 7

# ### Barvy pokojů
#
# Kolika způsoby vymalujeme tři různé pokoje čtyřmi barvami? Určete počet, pokud se barvy mohou
# opakovat, a pokud musí mít každý pokoj jinou barvu.
#
# **Postup řešení.** Pokoje rozlišujeme; jde o variace s opakováním a bez opakování.

# a) Vymalujte tři pokoje čtyřmi barvami s opakováním.
# Každý pokoj má čtyři možnosti; použijeme variace s opakováním.
variace_opak(4, 3)

# b) Vymalujte pokoje různými barvami.
# Na pořadí pokojů záleží a barvy neopakujeme; použijeme variace.
variace(4, 3)

# ### Vedení výboru
#
# Osmičlenný výbor vybírá tříčlenné vedení. Kolik možností má bez rozlišení funkcí a kolik při
# obsazení funkcí předsedy, místopředsedy a tajemníka?
#
# **Postup řešení.** Bez funkcí na pořadí nezáleží, s funkcemi záleží.

# a) Vyberte tříčlenné vedení bez rozlišení funkcí.
# Na pořadí nezáleží; vybíráme kombinaci tří z osmi členů.
kombinace(8, 3)

# b) Obsaďte tři různé funkce.
# Přiřazení funkcí rozlišujeme; jde o variace bez opakování.
variace(8, 3)

# ### Registrační značky
#
# Kolik značek tvořených třemi písmeny následovanými čtyřmi číslicemi lze sestavit z 26 písmen a
# číslic 0–9? Znaky se mohou opakovat.
#
# **Postup řešení.** Sedm pozic volíme nezávisle. Jde o zjednodušený model značek.

variace_opak(26, 3) * variace_opak(10, 4)

# ### Vagóny
#
# Kolika způsoby seřadíme devět navzájem různých vagónů za lokomotivu?
#
# **Postup řešení.** Seřazujeme všechny prvky bez opakování.

permutace(9)

# ### Třídní výbor
#
# Ve třídě je 12 chlapců a osm dívek. Kolika způsoby vybereme čtyřčlenný výbor
#
# - **a)** bez omezení,
#
# - **b)** se dvěma chlapci a dvěma dívkami,
#
# - **c)** s alespoň jedním chlapcem?
#
# **Postup řešení.** V bodě
#
# - **c)** odečteme výbory tvořené pouze dívkami.

# a) Vyberte libovolný čtyřčlenný třídní výbor.
# Volíme čtyři z celkem dvaceti studentů bez pořadí.
kombinace(20, 4)

# b) Vyberte dva chlapce a dvě dívky.
# Počty obou nezávislých výběrů vynásobíme.
kombinace(12, 2) * kombinace(8, 2)

# c) Vyberte výbor s alespoň jedním chlapcem.
# Od všech výborů odečteme výbory složené pouze z dívek.
kombinace(20, 4) - kombinace(8, 4)

# ### Zmrzlinový pohár
#
# Ze sedmi druhů zmrzliny vybíráme tři kopečky. Určete počty možností
#
# - **a)** bez opakování a bez pořadí,
#
# - **b)** s opakováním a bez pořadí,
#
# - **c)** bez opakování s pořadím a
#
# - **d)** s opakováním s pořadím.
#
# **Postup řešení.** Postupně použijeme kombinace, kombinace s opakováním a oba druhy variací.

# a) Vyberte tři kopečky bez opakování a bez pořadí.
# Použijeme kombinace tří ze sedmi druhů.
kombinace(7, 3)

# b) Vyberte tři kopečky s opakováním a bez pořadí.
# Počítáme kombinace s opakováním ze sedmi druhů.
kombinace_opak(7, 3)

# c) Vyberte kopečky bez opakování s pořadím.
# Rozlišujeme pořadí tří různých druhů; použijeme variace.
variace(7, 3)

# d) Vyberte kopečky s opakováním a s pořadím.
# Na každé ze tří pozic může být kterýkoli druh.
variace_opak(7, 3)

# ### Anagramy
#
# Kolik anagramů mají slova VOLANT a MATEMATIKA? Anagramy slova STATISTIKA jsou v původní sbírce
# (příklad 13).
#
# **Postup řešení.** Ve slově MATEMATIKA jsou tři A, dvě M a dvě T.

# a) Určete počet anagramů slova VOLANT.
# Šest písmen je různých; použijeme permutace.
permutace(6)

# b) Určete počet anagramů slova MATEMATIKA.
# Opakovaná A, M a T zohledníme permutacemi s opakováním.
permutace_opak(c(3, 2, 2, 1, 1, 1))

# ## Původní ze sbírky
# ### Příklad 1.
#
# Které heslo je bezpečnější?
# * Heslo o délce osm znaků složené pouze z číslic.
# * Heslo o délce pět znaků složené pouze z písmen anglické abecedy.
# Předpokládáme náhodnou rovnoměrnou volbu hesla; porovnáváme počet možností pro hrubé hledání.

# a) Spočtěte počet osmimístných číselných hesel.
# Osm pozic volíme nezávisle z deseti číslic.
pocet_ciselnych_hesel <- variace_opak(10, 8)
pocet_ciselnych_hesel

# b) Spočtěte počet pětimístných písmenných hesel a porovnejte bezpečnost.
# Při rovnoměrné volbě porovnáme počty možností pro hrubé hledání.
pocet_pismennych_hesel <- variace_opak(26, 5)
pocet_ciselnych_hesel / pocet_pismennych_hesel
# Číselné heslo má přibližně 8,42krát více možností.

# ### Příklad 2.
#
# Jak dlouho by trvalo vyřešení problému obchodního cestujícího pro n = 10 měst hrubou silou,
# jestliže vyhodnocení délky každé z možných cest trvá 1 µs?
#
# 1. Kolik je možných setřízení pro n = 10 měst?
# 2. Pokud jsou cesty symetrické (z A do B je stejná vzdálenost jako z B do A), kolik je unikátních
# cyklů?

# 1) Spočtěte setřízení deseti měst.
# Rozlišujeme všechna pořadí; použijeme permutaci.
n <- 10
permutace(n)

# 2) Spočtěte unikátní symetrické cykly a čas jejich prohledání.
# Fixujeme počáteční město a ztotožníme oba směry; každá trasa trvá jednu mikrosekundu.
pocet <- permutace(n - 1) / 2
pocet
cas <- pocet / 1000000
cas

# ### Příklad 3.
#
# Jak rozdělit kořist mezi 2 loupežníky, aby dostali oba věci ve stejné hodnotě (případně co
# nejbližší hodnotě). Tj. lze rozdělit N zadaných čísel do dvou skupin tak, aby součet čísel v obou
# skupinách byl stejný (nebo alespoň co nejbližší)?
#
# **Kolik možností by bylo třeba vyzkoušet, pokud bychom úlohu řešili hrubou silou?**
# Loupežníky rozlišujeme a připouštíme i prázdnou skupinu. Počítáme pouze počet přiřazení, nikoli
# počet rozdělení se stejnou hodnotou.

pocet_predmetu <- 10
pocet_loupezniku <- 2
variace_opak(pocet_loupezniku, pocet_predmetu)

# ### Příklad 4.
#
# Kolik anagramů slova "AUTO" můžeme vytvořit?
#
# Kolik anagramů slova "AUTOMOBILKA" můžeme vytvořit? Kolik z nich začíná na "K"?

# a) Určete počet anagramů slova AUTO.
# Čtyři různá písmena můžeme libovolně permutovat.
permutace(4)

# b) Určete počet anagramů slova AUTOMOBILKA.
# Zohledníme dvě A a dvě O mezi jedenácti písmeny.
permutace_opak(c(2, 2, 1, 1, 1, 1, 1, 1, 1))

# c) Určete počet anagramů začínajících na K.
# Pevně umístíme K; permutujeme zbývajících deset písmen.
permutace_opak(c(2, 2, 1, 1, 1, 1, 1, 1))

# ### Příklad 5.
#
# V obchodě mají 6 druhů barevných hrníčků.
# - Kolika různými způsoby můžeme koupit 4 různobarevné hrníčky?
# - Kolika různými možnostmi můžeme nakoupit 5 hrníčků (pokud nám nevadí více od stejné barvy)?
# - Jak se situace změní, pokud budou mít od každého pouze 4 kusy (a nám nevadí více stejné barvy)?

# a) Kupte čtyři různobarevné hrníčky ze šesti druhů.
# Vybíráme bez pořadí a opakování.
kombinace(6, 4)

# b) Kupte pět hrníčků s povoleným opakováním barev.
# Počítáme kombinace s opakováním.
kombinace_opak(6, 5)

# c) Kupte pět hrníčků, pokud jsou od každé barvy jen čtyři.
# Odečteme šest nákupů tvořených pěti hrníčky jediné barvy.
kombinace_opak(6, 5) - 6

# ### Příklad 6. (sbírka kap. 1, př. 7,8)
#
# Z urny se třemi koulemi, dvěma červenými a jednou bílou, budou současně vybrány dvě koule.
# Student a učitel uzavřou sázku. Pokud budou obě koule stejné barvy, vyhraje student. Pokud
# budou mít koule různou barvu, vyhraje učitel.
# - Je hra férová? Jaké jsou pravděpodobnosti výhry učitele a studenta?
# - Jakou kouli je třeba přidat, aby hra byla férová?

# a) Posuďte férovost hry a pravděpodobnosti obou výher.
# Student vyhraje jen při výběru obou červených koulí; učitel při doplňkovém jevu.
pravdepodobnost_student <- kombinace(2, 2) / kombinace(3, 2)
pravdepodobnost_ucitel <- 1 - pravdepodobnost_student
c(student = pravdepodobnost_student, ucitel = pravdepodobnost_ucitel)

# b) Určete, kterou kouli přidat pro férovou hru.
# Přidáme červenou; dvě červené pak vytáhneme s pravděpodobností 1/2.
kombinace(3, 2) / kombinace(4, 2)

# ### Příklad 7.
#
# V balíčku je 5 různých párů ponožek (levá a pravá ponožka je vždy stejná).
# - Kolik různých dvojic ponožek lze vybrat?
# - Kolika různými způsoby se mohu obout? (tj. záleží na tom co je na které noze)
# Počítáme barevné kombinace; dvě ponožky téhož páru nerozlišujeme.

# a) Spočtěte barevné dvojice ponožek bez pořadí.
# Stejné ponožky nerozlišujeme; každá z pěti barev smí být zastoupena dvakrát.
kombinace_opak(n = 5, k = 2)

# b) Spočtěte možnosti obutí při rozlišení levé a pravé nohy.
# Použijeme variace s opakováním; druhý výraz je ekvivalentní kontrola.
variace_opak(n = 5, k = 2)
kombinace_opak(n = 5, k = 2) * 2 - 5

# ### Příklad 8.
#
# Mám 12 závaží o hmotnostech 1,2,...,12 kg.
# - Kolika způsoby je mohu rozdělit na 2 hromádky?
# - Kolika způsoby je mohu rozdělit na 3 hromádky?
# - Kolika způsoby je mohu rozdělit na 3 hromádky, má-li na všech být stejný počet závaží?
# - Kolika způsoby je mohu rozdělit na 3 hromádky o stejném počtu závaží, pokud hmotnost žádné z
# nich nesmí překročit 40 kg?
# Hromádky nerozlišujeme a každá musí být neprázdná. V posledních dvou bodech má každá čtyři závaží.

# 1) Rozdělte dvanáct závaží do dvou neprázdných hromádek.
# Odečteme dvě prázdná přiřazení a vydělíme záměnou označení hromádek.
(variace_opak(2, 12) - 2) / permutace(2)

# 2) Rozdělte závaží do tří neprázdných hromádek.
# Inkluzí a exkluzí odstraníme prázdné skupiny; poté vydělíme počtem jejich pořadí.
(variace_opak(3, 12) - 3 * variace_opak(2, 12) + 3) / permutace(3)

# 3) Rozdělte závaží do tří stejně početných hromádek.
# Počítáme rozdělení do skupin po čtyřech a ztotožníme pořadí skupin.
# 3.
permutace_opak(c(4, 4, 4)) / permutace(3)
# nebo
kombinace(12, 4) * kombinace(8, 4) * kombinace(4, 4) / permutace(3)

# 4) Navíc omezte hmotnost každé hromádky na 40 kg.
# Odečteme případy se dvěma možnými příliš těžkými čtveřicemi.
# 4.
# kolik je možností, které nejsou validní, tedy obsahují hromádku s více než 40 kg?
# {9,10,11,12} se součtem 42,
# {8,10,11,12} se součtem 41.
# tedy pro obě možnosti se jedná o úlohu rozmístění zbylých 8 závaží do 2 hromádek
permutace_opak(c(4, 4)) / permutace(2)
permutace_opak(c(4, 4, 4)) / permutace(3) - 2 * (permutace_opak(c(4, 4)) / permutace(2))

# ### Příklad 9.
#
# Mám 20 semínek od každého ze tří druhů zeleniny (mrkev, ředkvička, celer). Bohužel se pomíchala.
# - Do truhlíku zasadím 5 náhodných semínek. Jaká je pravděpodobnost, že mezi nimi budou alespoň tři
# ředkvičky?
# - Do truhlíku zasadím 5 náhodných semínek. Jaká je pravděpodobnost, že mezi nimi bude více mrkví
# než celerů?

# a) Určete pravděpodobnost alespoň tří ředkviček.
# Sečteme disjunktní případy se třemi, čtyřmi a pěti ředkvičkami.
# 1.
# počet všech možností výběru pěti semínek
kombinace(60, 5)
# počet možností výběru kde jsou právě 3 ředkvičky
kombinace(20, 3) * kombinace(40, 2)
# počet možností výběru kde jsou právě 4 ředkvičky
kombinace(20, 4) * kombinace(40, 1)
# počet možností výběru kde je právě 5 ředkviček
kombinace(20, 5)

# pravděpodobnost, že výběr obsahuje alespoň 3 ředkvičky
(kombinace(
  20,
  3
) * kombinace(
  40,
  2
) + kombinace(
  20,
  4
) * kombinace(
  40,
  1
) + kombinace(
  20,
  5
)) / kombinace(
  60,
  5
)

# b) Určete pravděpodobnost většího počtu mrkví než celerů.
# Odečteme shodné počty; zbytek se díky symetrii rozdělí napůl.
# 2.
# kolik je možností kdy bude přesně stejně mrkví a celerů (0 a 0) (1 a 1) a (2 a 2)
kombinace(20, 5)
kombinace(20, 3) * kombinace(20, 1) * kombinace(20, 1)
kombinace(20, 1) * kombinace(20, 2) * kombinace(20, 2)

# ve zbytku možností je to půl na půl, více mrkví nebo více celerů
((kombinace(60, 5) - (
  kombinace(20, 5) +
    kombinace(20, 3) * kombinace(20, 1) * kombinace(20, 1) +
    kombinace(20, 1) * kombinace(20, 2) * kombinace(20, 2))) / 2) / kombinace(60, 5)
