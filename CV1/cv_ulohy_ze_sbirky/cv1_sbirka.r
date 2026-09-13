# Generováno z CV1/cv_ulohy_ze_sbirky/cv1_sbirka.ipynb. Upravujte zdrojový notebook.


# # Cvičení 1 — Kombinatorika: původní sbírka
#
# Adéla Vrtková, Michal Béreš, Martina Litschmannová
#
# Další původní úlohy; doplňující zadání najdete v [hlavním notebooku](../kombinatorika.ipynb).

# ## Variace
#
# V(n,k) - variace bez opakování, první argument bude celkový počet entit, druhý argument velikost
# výběru

# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

variace <- function(n, k) {
  factorial(n) / factorial(n - k)
}

# V*(n,k) - variace s opakováním

variace_opak <- function(n, k) {
  return(n^k)
}

# ## Permutace
#
# P(n)=V(n,n) - permutace

permutace <- function(n) {
  return(variace(n, n))
}

# P*(n1,n2,n3,....,nk) - permutace s opakováním, vstup bude vektor s jednotlivými počty unikátních
# entit

permutace_opak <- function(pocty) {
  factorial(sum(pocty)) / prod(factorial(pocty))
}

# ## Kombinace
#
# C(n,k) - kombinace

kombinace <- function(n, k) {
  return(choose(n, k)) # funkce pro kombinace již existuje v R a jmenuje se choose
}

# C*(n,k) - kombinace s opakováním

kombinace_opak <- function(n, k) {
  return(choose(n + k - 1, k)) # použijeme známý vzorec
}

# ## Jak volit kombinatorický postup
#
# Nejprve určíme, zda rozlišujeme pořadí a zda se mohou prvky opakovat. Pro výběr $k$ prvků z $n$
# tak dostáváme
# $$
# V(n,k)=\frac{n!}{(n-k)!},\qquad V^*(n,k)=n^k,
# $$
# $$
# P(n)=n!,\qquad
# P^*(n_1,\ldots,n_r)=\frac{(n_1+\cdots+n_r)!}{n_1!\cdots n_r!},
# $$
# a
# $$
# C(n,k)=\binom nk,\qquad C^*(n,k)=\binom{n+k-1}{k}.
# $$
# V kódu tyto případy zapisujeme pomocí již definovaných funkcí `variace`, `variace_opak`,
# `permutace`, `permutace_opak`, `kombinace` a `kombinace_opak`. Před použitím vzorce ověříme jeho
# předpoklady; například výběr bez opakování vyžaduje $k\leq n$.
#
# Složené úlohy rozložíme na kroky. Po sobě prováděné nezávislé volby násobíme, vzájemně se
# vylučující případy sčítáme a podmínku „alespoň“ často řešíme doplňkem. Pokud jsme každé neoznačené
# rozdělení započítali ve všech $r!$ pořadích skupin, vydělíme počet hodnotou `permutace(r)`. Při
# zákazu prázdných skupin použijeme princip inkluze a exkluze; pro tři označené skupiny například
# $$
# 3^n-\binom31 2^n+\binom32 1^n.
# $$
#
# V konečném prostoru stejně pravděpodobných možností je pravděpodobnost podíl příznivých a všech
# možností. `combn()` může malé neuspořádané výběry vypsat a `sample()` ukázat náhodné pořadí;
# `set.seed()` zajišťuje opakovatelnost ukázky. Výpis ani simulace nenahrazují přesný kombinatorický
# výpočet.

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
# | `data.frame()` | `…` | Vytvoříme tabulku se sloupci, které mohou mít různé datové typy. |
# | `factorial()` | `x` | Spočteme faktoriál; používáme jej také uvnitř vlastních kombinatorických
# funkcí. |
# | `choose()` | `n`, `k` | Spočteme kombinační číslo; v kombinatorických řešeních jej zastupuje
# funkce `kombinace()`. |
# | `combn()` | `x`, `m` | Vypíšeme všechny kombinace dané velikosti, například možné dvojice
# kuliček. |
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
# | `set.seed()` | `seed` | Nastavíme počáteční stav generátoru pro opakovatelné simulace. |
# | `sample()` | `x` | Provedeme náhodný výběr; `replace` určuje, zda se prvky mohou opakovat. |
# | `paste()` | `…` | Sestavíme textové popisky; `paste0` spojuje bez výchozí mezery. |
# | `par()` | `bg` | Nastavíme vzhled základních grafů, zejména bílé pozadí a rozložení panelů. |
# | `pdf.options()` | `bg` | Nastavíme bílé pozadí nových grafických zařízení používaných
# notebookem. |

# ## Původní ze sbírky
#
# ### Příklad 1.
#
# V prodejně mají k dispozici tři typy zámků. Pro otevření prvního
# zámku je nutno zmáčknout čtyři z deseti tlačítek označených číslicemi 0 až 9. (Na pořadí nezáleží
# - tlačítka zůstávají zmáčknuta.)
# Druhý zámek se otevře pokud zmáčkneme šest tlačítek z deseti.
# Pro otevření třetího zámku je nutno nastavit správnou kombinaci
# na čtyřech kotoučích. Který z těchto zámků nejlépe chrání před
# zloději?
# U každého kotouče předpokládáme deset číslic. Kódy jsou rovnoměrné; porovnáváme náhodný první
# pokus.

# a) Spočtěte možnosti prvního zámku.
# Čtyři stisknutá tlačítka vybíráme bez pořadí z deseti.
prvni_zamek <- kombinace(10, 4)
prvni_zamek

# b) Spočtěte možnosti druhého zámku.
# Vybíráme šest tlačítek z deseti bez pořadí.
druhy_zamek <- kombinace(10, 6)
druhy_zamek

# c) Spočtěte možnosti třetího zámku a porovnejte ochranu.
# Čtyři kotouče volíme nezávisle; nejvíce kódů znamená nejnižší šanci náhodného otevření.
treti_zamek <- variace_opak(10, 4)
pocty_kodu <- c(prvni_zamek, druhy_zamek, treti_zamek)
data.frame(zamek = 1:3, pocet_kodu = pocty_kodu, pravdepodobnost_otevreni = 1 / pocty_kodu)

# ### Příklad 2.
#
# V prodejně nabízejí dva druhy zamykání kufříku. První kufřík se zamyká šifrou, která se skládá
# z šesti číslic. Druhý kufřík se zamyká dvěma zámky, které se otevírají současně. Šifra každého
# z nich se skládá ze tří číslic. Určete pro každý kufřík pravděpodobnost otevření zlodějem při
# prvním pokusu. Který typ zámku je bezpečnější?

# a) Určete pravděpodobnost otevření šestimístného kódu.
# Jeden správný kód vybíráme ze všech variací s opakováním.
1 / variace_opak(10, 6)

# b) Určete pravděpodobnost současného otevření dvou třímístných kódů.
# Nezávislé počty možností násobíme. Při současném pokusu jsou oba kufříky stejně bezpečné.
1 / (variace_opak(10, 3) * variace_opak(10, 3))

# ### Příklad 3.
#
# V urně je 40 koulí - 2 červené a 38 bílých. Z urny náhodně vytáhneme 2 koule. S jakou
# pravděpodobností budou obě červené?

poc_moz <- kombinace(40, 2)
poc_priz <- kombinace(2, 2)
prob <- poc_priz / poc_moz
paste("pravdepodobnost je: ", prob)

# ### Příklad 4.
#
# Student si měl ke zkoušce připravit odpovědi na 40 otázek. Na dvě otázky, které mu dal zkoušející,
# neuměl odpovědět a tak řekl „To mám smůlu! To jsou jediné dvě otázky, na které neumím odpovědět.“
# S jakou pravděpodobností mluví pravdu?
# Z těchto údajů neurčíme pravděpodobnost pravdivosti výroku. Spočtěte místo toho pravděpodobnost
# náhodného výběru dvou neznámých otázek za předpokladu, že student skutečně nezná právě dvě.

1 / choose(40, 2)

# ### Příklad 5.
#
# Test z chemie žák složí, pokud v seznamu 40 chemických sloučenin podtrhne jediné dva aldehydy,
# které v seznamu jsou. Jaká je pravděpodobnost, že test složí žák, který provede výběr
# sloučenin náhodně?

1 / choose(40, 2)

# ### Příklad 6.
#
# Ze zahraničí se vracela skupina 40 turistů a mezi nimi byli 2 pašeráci. Na hranici celník 2
# turisty
# vyzval k osobní prohlídce a ukázalo se, že oba dva jsou pašeráci. Zbylí turisté na to reagovali:
# „Celník měl opravdu štěstí!“, „Pašeráky někdo udal!“, . . .. Jak se postavit k těmto výrokům?
# Je oprávněné podezření, že pašeráky někdo udal?

1 / choose(40, 2)
# Malá pravděpodobnost při náhodné kontrole sama o sobě neprokazuje udání.
# Pro pravděpodobnost udání by byl nutný model dalších informací.

# ### Příklad 7.
#
# Z urny se třemi koulemi, dvěma červenými a jednou bílou, budou současně vybrány dvě koule.
# Student a učitel uzavřou sázku. Pokud budou obě koule stejné barvy, vyhraje student. Pokud
# budou mít koule různou barvu, vyhraje učitel. Je hra férová? Jaké jsou pravděpodobnosti výhry
# učitele a studenta?

# a) Určete pravděpodobnosti výhry studenta a učitele.
# Student potřebuje dvě červené koule; různobarevný výběr je doplňkový jev.
combn(c("cervena", "cervena", "bila"), 2)
c(student = kombinace(2, 2) / kombinace(3, 2), ucitel = 2 / 3)

# b) Posuďte férovost hry.
# Pravděpodobnosti 1/3 a 2/3 se liší; při stejných sázkách hra není férová.

# ### Příklad 8.
#
#
# Hra popsaná v příkladu 7 nebyla férová. Jakou kouli (červenou nebo bílou) musíme do urny přidat,
# aby hra férová byla?

# Přidání červené koule vede k férové hře.
choose(3, 2) / choose(4, 2)
# Přidání bílé koule férovou hru nevytvoří.
(choose(2, 2) + choose(2, 2)) / choose(4, 2)

# ### Příklad 9.
#
# Chcete hrát Člověče nezlob se, ale ztratila se hrací kostka. Čím a jak lze nahradit hrací kostku,
# máte-li k dispozici hrací karty (balíček 32 karet) a 4 různobarevné kuličky?
# Stačí rovnoměrně vytáhnout dvě ze čtyř kuliček bez vracení: šest barevných dvojic přiřadíme
# hodnotám kostky. Alternativně rozdělíme 30 karet do šesti pětic; zbylé dvě znamenají opakování
# tahu.

# a) Nahraďte kostku čtyřmi různobarevnými kuličkami.
# Šest stejně pravděpodobných dvojic bez pořadí přiřadíme výsledkům 1 až 6.
kombinace(4, 2)
combn(c("cervena", "modra", "zelena", "zluta"), 2)

# b) Nahraďte kostku balíčkem 32 karet.
# Třicet karet rozdělíme do šesti stejně velkých skupin; zbylé dvě znamenají opakování tahu.
30 / 6

# ### Příklad 10.
#
# Chcete hrát Člověče nezlob se, ale ztratila se hrací kostka. Jak lze nahradit hrací kostku,
# máte-li
# k dispozici 3 různobarevné kuličky?
# Kuličky náhodně vytahujeme bez vracení a zaznamenáme pořadí všech tří. Šest stejně pravděpodobných
# pořadí přiřadíme číslům 1–6.

factorial(3)
set.seed(123)
sample(c("cervena", "modra", "zelena"))

# ### Příklad 11.
#
# V prodejně vozů Škoda mají v měsíci únoru prodejní akci. Ke standardnímu vybavení nabízejí
# 3 položky z nadstandardní výbavy zdarma. Nadstandardní výbava zahrnuje 7 položek:
# - tempomat, vyhřívání sedadel, zadní airbagy, xenonová světla, stropní okénko, bezpečnostní
# zámek převodovky, speciální odolný metalízový lak.
#
# Kolik možností má zákazník, jak zvolit 3 položky z nadstandardní výbavy?

kombinace(7, 3)

# ### Příklad 12.
#
#  Při zkoušce si do 5. řady sedlo 12 studentů. Zkoušející chce určit sám, jak tyto studenty v řadě
# rozesadit.
# - Kolik je možností jak studenty rozesadit?
# - Student Brahý žádá, aby mohl sedět na kraji a odejít dříve, aby stihl vlak. Kolik je možností
# jak studenty rozesadit, chce-li zkoušející vyhovět požadavku studenta Brahého?
# - Kolik je možností jak studenty rozesadit, nesmějí-li Pažout a Horáček sedět vedle sebe?
# Předpokládáme řadu s přesně 12 místy.

# a) Spočtěte všechna rozesazení dvanácti studentů.
# Studenty rozlišujeme a permutujeme všech dvanáct míst.
factorial(12)

# b) Umístěte Brahého na kraj.
# Vybereme jeden ze dvou krajů a permutujeme zbývajících jedenáct studentů.
2 * factorial(11)

# c) Oddělte Pažouta a Horáčka.
# Od všech rozesazení odečteme obě pořadí sousední dvojice jako jediného bloku.
factorial(12) - 2 * factorial(11)

# ### Příklad 13.
#
# Kolik anagramů lze vytvořit ze slova STATISTIKA?

# STATISTIKA: S dvakrát, T třikrát, A dvakrát, I dvakrát, K jednou.
permutace_opak(c(2, 3, 2, 2, 1))

# ### Příklad 14.
#
# V Tescu dostali nové zboží – 6 druhů chlapeckých trik. Od každého druhu mají alespoň 7 kusů.
# Maminka chce synovi koupit 4 trika. Kolik je možností, jak je vybrat
# - mají-li být všechna různá?
# - připouští-li, že mohou být všechna stejná?

# a) Vyberte čtyři různá trika ze šesti druhů.
# Na pořadí nezáleží a druhy se neopakují.
kombinace(6, 4)

# b) Připusťte opakování druhů trik.
# Použijeme kombinace s opakováním; zásoba každého druhu dostačuje.
kombinace_opak(6, 4)

# ### Příklad 15.
# Kolik hesel délky 5 můžeme vytvořit ze znaků abecedy
# - nejsou-li rozlišována velká a malá písmena?
# - jsou-li rozlišována velká a malá písmena?

# a) Spočtěte hesla bez rozlišení velikosti písmen.
# Na každé z pěti pozic volíme z 26 znaků s opakováním.
variace_opak(26, 5)

# b) Rozlišujte velká a malá písmena.
# Abeceda má nyní 52 znaků; počet pozic zůstává pět.
variace_opak(52, 5)
