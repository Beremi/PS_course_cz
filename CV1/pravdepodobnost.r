# Generováno z CV1/pravdepodobnost.ipynb. Upravujte zdrojový notebook.


# # Cvičení 1 — Pravděpodobnost
#
# Michal Béreš, Adéla Vrtková, Martina Litschmannová

# ## Základní pojmy a pravidla
#
# Základní prostor $\Omega$ obsahuje všechny výsledky náhodného pokusu. Jev $A$ je množina výsledků,
# při kterých nastává sledovaná situace. V konečném prostoru můžeme za jev považovat každou
# podmnožinu; v obecném prostoru pracujeme s určeným systémem měřitelných podmnožin. Elementární jev
# obsahuje jediný výsledek.
#
# Pravděpodobnost je funkce přiřazující jevům čísla. Platí $0\leq P(A)\leq1$, $P(\Omega)=1$ a pro
# navzájem disjunktní jevy $A_1,A_2,\ldots$ také
# $$P\!\left(\bigcup_{i=1}^{\infty}A_i\right)=\sum_{i=1}^{\infty}P(A_i).$$
#
# Pokud jsou všechny výsledky konečného prostoru stejně pravděpodobné, počítáme pravděpodobnost jako
# podíl počtu příznivých a všech výsledků. Obecně platí
# $$P(A^c)=1-P(A),\qquad P(A\cup B)=P(A)+P(B)-P(A\cap B).$$
#
# **Podmíněná pravděpodobnost** je
# $$P(A\mid B)=\frac{P(A\cap B)}{P(B)},\qquad P(B)>0.$$
# Nezávislost znamená $P(A\cap B)=P(A)P(B)$. Nezaměňujeme ji s disjunktností: dva jevy s kladnou
# pravděpodobností, které nemohou nastat současně, nejsou nezávislé.
#
# **Úplná pravděpodobnost.** Nechť $B_1,\ldots,B_n$ tvoří rozklad $\Omega$ na navzájem disjunktní
# jevy s kladnými pravděpodobnostmi. Pak
# $$P(A)=\sum_{i=1}^{n}P(B_i)P(A\mid B_i).$$
#
# **Bayesova věta.** Je-li navíc $P(A)>0$, pak
# $$P(B_k\mid A)=\frac{P(B_k)P(A\mid B_k)}{\sum_{i=1}^{n}P(B_i)P(A\mid B_i)}.$$
#
# Před každým výpočtem určíme model: které výsledky jsou stejně pravděpodobné, co je podmínkou a kde
# předpokládáme nezávislost.

# ## Postupy používané v úlohách
#
# V konečném prostoru stejně pravděpodobných výsledků určíme čitatel i jmenovatel stejnou
# kombinatorickou konvencí. Nejsou-li výsledky stejně pravděpodobné, přiřadíme jim doložené váhy
# $w_i$ a normalizujeme je jako $p_i=w_i/\sum_jw_j$; prosté počítání výsledků by bylo chybné. U
# opakovaných nezávislých pokusů pravděpodobnosti násobíme; událost „alespoň jednou“ obvykle
# počítáme doplňkem $1-P(\text{ani jednou})$. U sériového systému musejí fungovat všechny prvky,
# zatímco u paralelního stačí alespoň jeden. Bez předpokladu nezávislosti tyto součiny obecně
# neplatí.
#
# Při rovnoměrném výběru bodu z délky nebo plochy používáme geometrickou pravděpodobnost
# $$
# P(A)=\frac{\text{míra příznivé oblasti}}{\text{míra celé oblasti}}.
# $$
# Pro hru s možnými čistými výhrami $z_i$ rozhoduje očekávaný čistý zisk $E(Z)=\sum_i z_iP(Z=z_i)$;
# kladná pravděpodobnost výhry sama výhodnost hry neurčuje.
#
# U diagnostického testu označíme prevalenci $p=P(D)$, senzitivitu $\mathrm{Se}=P(+\mid D)$ a
# specificitu $\mathrm{Sp}=P(-\mid D^c)$. Pozitivní a negativní prediktivní hodnota podmiňují
# opačným směrem a získáme je Bayesovou větou. Je-li $q=P(+)$ pozorovaný podíl pozitivních, pak při
# přenositelnosti parametrů testu
# $$
# q=\mathrm{Se}\,p+(1-\mathrm{Sp})(1-p),\qquad
# p=\frac{q+\mathrm{Sp}-1}{\mathrm{Se}+\mathrm{Sp}-1},
# $$
# pokud je jmenovatel nenulový. Relativní riziko je $P(D\mid E)/P(D\mid E^c)$; popisuje asociaci,
# nikoli sám o sobě příčinu.
#
# Simulace v R opakuje zadaný pravděpodobnostní mechanismus a relativní četností kontroluje
# analytický výsledek. Před generováním nastavíme `set.seed(123)`. Simulace poskytuje numerickou
# aproximaci s náhodnou chybou, ne důkaz ani náhradu přesného výpočtu.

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
# | `mean()` | `x` | Spočteme aritmetický průměr; v simulaci také podíl úspěchů z logických hodnot.
# |
# | `length()` | `x` | Zjistíme počet prvků vektoru nebo rozsah výběru. |
# | `sqrt()` | `x` | Vypočteme odmocninu, například směrodatnou odchylku z rozptylu. |
# | `set.seed()` | `seed` | Nastavíme počáteční stav generátoru pro opakovatelné simulace. |
# | `sample.int()` | `n`, `size` (velikost výběru), `replace` | Provedeme náhodný výběr; `replace`
# určuje, zda se prvky mohou opakovat. |
# | `par()` | `bg` | Nastavíme vzhled základních grafů, zejména bílé pozadí a rozložení panelů. |
# | `pdf.options()` | `bg` | Nastavíme bílé pozadí nových grafických zařízení používaných
# notebookem. |
# | `porucha_paralelni()` | `p` | Vyjádříme poruchu paralelního bloku při nezávislosti součástek. |
# | `porucha_seriovy()` | `p` | Vyjádříme poruchu sériového bloku jako doplněk fungování všech
# součástek. |

# ## Doplňující úlohy
#
# Úlohy vycházejí z materiálů Martiny Litschmannové ke cvičením. Přehled podkladů dostupných v kurzu
# najdete v [mapě zdrojů](../docs/source-map.md#cv1).
#
# Medicínské údaje níže jsou parametry převzatých početních úloh.

# ### Ověření základních pravidel
#
# Rozhodněte a zdůvodněte:
#
# - **a)** Vychází klasická definice ze stability relativních četností?
#
# - **b)** Určují Kolmogorovovy axiomy pravděpodobnosti jednotlivých výsledků?
#
# - **c)** Mohou být jevy s pravděpodobnostmi 0,7 a 0,5 disjunktní?
#
# - **d)** Je deset panen při spravedlivých hodech mincí méně pravděpodobných než deset sudých
# výsledků při spravedlivých hodech kostkou? Dále napište pravidla pro podmíněnou pravděpodobnost,
# průnik a sjednocení obecných, disjunktních a nezávislých jevů.
#
# **Postup řešení.**
#
# - **a)** Ne: klasická definice počítá stejně pravděpodobné výsledky.
#
# - **b)** Ne: axiomy omezují přípustné přiřazení, ale neurčují model.
#
# - **c)** Ne: průnik má pravděpodobnost alespoň 0,2.
#
# - **d)** Ne: při nezávislých hodech jsou pravděpodobnosti stejné. Obecně $P(A\cap B)=P(A\mid
# B)P(B)=P(B\mid A)P(A)$ a $P(A\cup B)=P(A)+P(B)-P(A\cap B)$. Pro disjunktní jevy je průnik prázdný.
# Pro nezávislé jevy dosadíme $P(A\cap B)=P(A)P(B)$. Podmíněné pravděpodobnosti vyžadují kladný
# jmenovatel.

# Příprava grafického prostředí.
# Bílé pozadí zajistí čitelnost grafů v tmavém motivu.
# Bílé pozadí grafů zajišťuje čitelnost i v tmavém motivu editoru.
pdf.options(bg = "white")
par(bg = "white")

# a) Vychází klasická definice ze stability relativních četností?
# Ne. Klasická definice počítá stejně pravděpodobné výsledky; četnosti popisuje jiný přístup.

# b) Určují axiomy pravděpodobnosti jednotlivých výsledků?
# Ne. Omezují přípustné přiřazení, ale konkrétní pravděpodobnostní model musíme zadat.

# c) Mohou být jevy s pravděpodobnostmi 0,7 a 0,5 disjunktní?
# Ne. Ze vzorce pro sjednocení má průnik pravděpodobnost nejméně 0,2.
0.7 + 0.5 - 1

# d) Porovnejte deset panen a deset sudých výsledků; uveďte pravidla pro jevy.
# Při nezávislých hodech násobíme pravděpodobnosti. Obě jsou (1/2)^10.
# P(A|B) = P(A průnik B)/P(B), pokud P(B)>0.
# P(A průnik B) = P(A|B)*P(B); P(A sjednocení B) = P(A)+P(B)-P(A průnik B).
# Pro disjunktní jevy je průnik prázdný, pro nezávislé má pravděpodobnost P(A)*P(B).
(1 / 2)^10
(3 / 6)^10

# ### Sériový a paralelní blok
#
# Každá z deseti nezávislých součástek selže s pravděpodobností p. Vyjádřete pravděpodobnost poruchy
# paralelního a sériového bloku.
#
# **Postup řešení.** Paralelní blok selže při poruše všech součástek, sériový při poruše alespoň
# jedné. Funkce umožní dosadit libovolné p od 0 do 1.

# a) Vyjádřete pravděpodobnost poruchy paralelního bloku.
# Při nezávislosti musí selhat všech deset součástek; ukážeme dosazení p = 0,1.
porucha_paralelni <- function(p) p^10
porucha_paralelni(0.1)

# b) Vyjádřete pravděpodobnost poruchy sériového bloku.
# Od jedničky odečteme pravděpodobnost, že fungují všechny součástky.
porucha_seriovy <- function(p) 1 - (1 - p)^10
porucha_seriovy(0.1)

# ### Vojenská kolona
#
# Kolonu tvoří dva vozy UAZ, tři Pragy V3S a čtyři Tatry 138. S jakou pravděpodobností budou při
# rovnoměrném náhodném seřazení všechna vozidla stejného typu vedle sebe?
#
# **Postup řešení.** Seřadíme tři bloky a uvnitř každého bloku jednotlivá vozidla. Všech devět
# vozidel zde rozlišujeme.

factorial(3) * factorial(2) * factorial(3) * factorial(4) / factorial(9)

# ### Alespoň jedno eso
#
# Z balíčku 32 karet se čtyřmi esy vytáhneme bez vracení tři karty. Jaká je pravděpodobnost alespoň
# jednoho esa?
#
# **Postup řešení.** Od jedničky odečteme pravděpodobnost výběru tří karet bez esa.

1 - choose(28, 3) / choose(32, 3)

# ### Rozlomená tyč
#
# Tyč délky 10 m rozlomíme v rovnoměrně zvoleném bodě. Jaká je pravděpodobnost, že kratší část bude
# delší než 4 m?
#
# **Postup řešení.** Místo lomu musí ležet mezi čtvrtým a šestým metrem.

(6 - 4) / 10

# ### Body v trojúhelníku
#
# Do kruhu o poloměru $R>0$ je vepsán rovnostranný trojúhelník. Čtyři body volíme nezávisle a
# rovnoměrně z kruhu. Jaká je pravděpodobnost, že všechny budou uvnitř trojúhelníka?
#
# **Postup řešení.** Obsah trojúhelníka je $3\sqrt{3}R^2/4$, obsah kruhu $\pi R^2$. Poměr obsahů
# umocníme na čtvrtou.

(3 * sqrt(3) / (4 * pi))^4

# ### Druhá karta
#
# Z balíčku 32 karet se čtyřmi esy vytáhneme bez vracení dvě karty. Určete pravděpodobnost, že druhá
# karta je eso,
#
# - **a)** víme-li, že první byla eso,
#
# - **b)** bez informace o první kartě.
#
# **Postup řešení.** Po prvním esu zbývají tři esa mezi 31 kartami. Bez podmínky má druhá pozice
# stejné rozdělení jako první.

# a) Určete pravděpodobnost druhého esa po prvním esu.
# Zbývají tři esa mezi 31 kartami.
3 / 31

# b) Určete pravděpodobnost druhého esa bez informace o první kartě.
# Každá pozice má stejné okrajové rozdělení; esa tvoří 4 z 32 karet.
4 / 32

# ### Kamery sondy
#
# Sonda má dvě nezávislé kamery. Každá se porouchá s pravděpodobností 0,1 a případná oprava se
# podaří s pravděpodobností 0,3. Jaká je pravděpodobnost, že nebude možné filmovat ani jednou?
# Předpokládejte také nezávislost výsledných stavů obou kamer po opravě.
#
# **Postup řešení.** Kamera zůstane nefunkční jen při poruše a neúspěšné opravě.

(0.1 * (1 - 0.3))^2

# ### Výrobní vada telefonu
#
# Telefon má výrobní vadu s pravděpodobností 0,02. Vada se v záruce projeví s pravděpodobností 0,70.
# Telefon bez výrobní vady se v záruce porouchá s pravděpodobností 0,01. Určete pravděpodobnost
# poruchy a podmíněnou pravděpodobnost výrobní vady při poruše.
#
# **Postup řešení.** Použijeme úplnou pravděpodobnost a Bayesovu větu.

# a) Určete pravděpodobnost poruchy telefonu.
# Sečteme větve s výrobní vadou a bez ní pomocí úplné pravděpodobnosti.
pravdepodobnost_poruchy <- 0.02 * 0.70 + 0.98 * 0.01
pravdepodobnost_poruchy

# b) Určete pravděpodobnost výrobní vady při poruše.
# Bayesovou větou vydělíme pravděpodobnost vady a poruchy celkovou pravděpodobností poruchy.
0.02 * 0.70 / pravdepodobnost_poruchy

# ### Přenos signálu
#
# Signál A se vysílá s pravděpodobností 0,84, signál B s pravděpodobností 0,16. Šestina signálů A se
# detekuje jako B a osmina signálů B jako A. Určete pravděpodobnost detekce A a pravděpodobnost
# skutečně vyslaného A při detekci A.
#
# **Postup řešení.** Rozlišíme vyslaný a přijatý signál.

# a) Určete pravděpodobnost detekce signálu A.
# Sečteme příspěvky správné detekce A a záměny B za A.
pravdepodobnost_detekce_a <- 0.84 * (1 - 1 / 6) + 0.16 / 8
pravdepodobnost_detekce_a

# b) Určete pravděpodobnost vyslání A při detekci A.
# Bayesovou větou podmíníme správnou detekci všemi detekcemi A.
0.84 * (1 - 1 / 6) / pravdepodobnost_detekce_a

# ### Spamový filtr
#
# Z příchozí pošty je 80 % spam. Filtr označí 90 % spamu a omylem i 15 % korektní pošty. Neoznačené
# zprávy dorazí do schránky. Určete podíl spamu ve schránce a pravděpodobnost, že označená zpráva je
# korektní.
#
# **Postup řešení.** Pro oba výsledky podmiňujeme jinou množinou zpráv.

# a) Určete podíl spamu mezi neoznačenými zprávami ve schránce.
# Podmíníme neoznačením a zohledníme spam i korektní poštu.
0.8 * 0.1 / (0.8 * 0.1 + 0.2 * 0.85)

# b) Určete pravděpodobnost korektní zprávy mezi označenými.
# Nyní podmiňujeme označením; jmenovatel proto tvoří jiná skupina zpráv.
0.2 * 0.15 / (0.8 * 0.9 + 0.2 * 0.15)

# ### Vlastnosti diagnostického testu
#
# U 2 030 osob jsme zaznamenali následující výsledky. Určete senzitivitu, specificitu, pozitivní a
# negativní prediktivní hodnotu a celkovou přesnost.
#
# | Výsledek testu | Nemoc přítomna | Nemoc nepřítomna | Celkem |
# | --- | ---: | ---: | ---: |
# | Pozitivní | 20 | 180 | 200 |
# | Negativní | 10 | 1 820 | 1 830 |
# | Celkem | 30 | 2 000 | 2 030 |
#
# **Postup řešení.** Senzitivitu a specificitu podmiňujeme zdravotním stavem, prediktivní hodnoty
# výsledkem testu. Přesnost je podíl správně klasifikovaných osob.

# a) Určete senzitivitu.
# Mezi nemocnými spočteme podíl pozitivně testovaných.
20 / 30

# b) Určete specificitu.
# Mezi zdravými spočteme podíl negativně testovaných.
1820 / 2000

# c) Určete pozitivní prediktivní hodnotu.
# Mezi pozitivními spočteme podíl nemocných.
20 / 200

# d) Určete negativní prediktivní hodnotu.
# Mezi negativními spočteme podíl zdravých.
1820 / 1830

# e) Určete celkovou přesnost.
# Počet správných pozitivních i negativních klasifikací dělíme celkovým počtem osob.
(20 + 1820) / 2030

# ### Odhad prevalence
#
# Test ze zdrojové úlohy (WANTAI) má zadanou senzitivitu 95,6 % a specificitu 95,2 %. Ve vzorku 26
# 549 osob má 3 070 pozitivní výsledek. Odhadněte prevalenci při platnosti zadaných parametrů v této
# populaci.
#
# **Postup řešení.** Pro podíl pozitivních $q$ a prevalenci $p$ platí
# $q=\mathrm{Se}\,p+(1-\mathrm{Sp})(1-p)$. Vyřešíme lineární rovnici; jde o bodový odhad.

podil_pozitivnich <- 3070 / 26549
odhad_prevalence <- (podil_pozitivnich + 0.952 - 1) / (0.956 + 0.952 - 1)
odhad_prevalence

# ### Kuřáci mezi nemocnými
#
# V modelové populaci je 20 % kuřáků. Riziko sledované nemoci je u kuřáků dvacetkrát větší než u
# nekuřáků. Jaký podíl nemocných tvoří kuřáci?
#
# **Postup řešení.** Základní riziko nekuřáka se v Bayesově podílu vykrátí; předpokládáme kladné
# riziko a přípustné pravděpodobnosti.

20 * 0.2 / (20 * 0.2 + 0.8)

# ### Relativní riziko
#
# V modelové populaci je 20 % kuřáků a mezi nemocnými je 90 % kuřáků. Určete poměr rizika nemoci u
# kuřáků a nekuřáků.
#
# **Postup řešení.** Podíl nemocných kuřáků vydělíme zastoupením kuřáků v populaci; analogicky pro
# nekuřáky. Nejde samo o sobě o důkaz příčinnosti.

(0.9 / 0.2) / (0.1 / 0.8)

# ## Původní ze sbírky
# ### Příklad 1.
# Určete pravděpodobnost, že při hodu 20stěnnou spravedlivou (férovou) kostkou padne číslo větší než
# 14.

vysledky <- 1:20
priznive_vysledky <- 15:20
length(priznive_vysledky) / length(vysledky)

# ### Příklad 2.
# Určete pravděpodobnost, že při hodu 20stěnnou kostkou padne číslo větší než 14, víte-li, že sudá
# čísla padají 2x častěji než lichá.
# Každé sudé číslo má dvojnásobnou pravděpodobnost oproti každému lichému číslu.

pravdepodobnost_liche <- 1 / 30
pravdepodobnost_sude <- 2 / 30
3 * pravdepodobnost_liche + 3 * pravdepodobnost_sude

# ### Příklad 3.
# Určete pravděpodobnost, že ve sportce uhodnete právě čtyři čísla. (Ve sportce se losuje 6 čísel ze
# 49.)

# kombinace jsou choose v R

# musíme trefit 4 z 6 a 2 z 43

(choose(6, 4) * choose(43, 2)) / choose(49, 6)

# ### Příklad 4.
# Z abecedního seznamu studentů zapsaných na dané cvičení vybere učitel prvních 12 a nabídne jim
# sázku: „Pokud se každý z Vás narodil v jiném znamení zvěrokruhu, dám každému z Vás 100 Kč. Pokud
# jsou však mezi Vámi alespoň dva studenti, kteří se narodili ve stejném znamení, dá mi každý z Vás
# 100 Kč.“ Vyplatí se studentům sázku přijmout? S jakou pravděpodobností studenti vyhrají?
# Pro tento zjednodušený model předpokládáme nezávislá a stejně pravděpodobná znamení.

# a) Určete pravděpodobnost výhry studentů.
# Ze všech stejně pravděpodobných přiřazení znamení vybereme ta bez opakování.
pravdepodobnost_vyhry <- factorial(12) / 12^12
pravdepodobnost_vyhry

# b) Posuďte, zda se sázka studentům vyplatí.
# Očekávaný čistý zisk je záporný; z hlediska jeho maximalizace sázku nepřijmeme.
100 * pravdepodobnost_vyhry - 100 * (1 - pravdepodobnost_vyhry)
# Očekávaný čistý zisk jednoho studenta je záporný.

# ### Příklad 5.
# Spočtěte pravděpodobnost toho, že z bodu 1 do bodu 2 bude protékat elektrický proud, je-li část
# el. obvodu včetně pravděpodobnosti poruch jednotlivých součástek vyznačen na následujícím obrázku.
# (Poruchy jednotlivých součástek jsou na sobě nezávislé.)
#
# ![Sériově zapojené A a B, za nimi paralelní C, D a E; čísla označují pravděpodobnosti
# poruch.](img/pravdepodobnost_obvod.png)

# A a B musí fungovat současně; u C, D, E stačí alespoň jedna funkční součástka.
pravdepodobnost_funkcni_ab <- (1 - 0.1) * (1 - 0.3)
pravdepodobnost_funkcni_cde <- 1 - 0.2 * 0.3 * 0.2
pravdepodobnost_funkcni_ab * pravdepodobnost_funkcni_cde

# ### Příklad 6.
# Ohrada má obdélníkový tvar, východní a západní stěna mají délku 40 m, jižní a severní pak 100 m. V
# této ohradě běhá kůň. Jaká je pravděpodobnost, že je k jižní stěně blíž než ke zbývajícím třem?
# Předpokládáme rovnoměrné rozdělení polohy koně po ploše ohrady. Příznivá oblast je lichoběžník o
# výšce 20 m a základnách 100 m a 60 m.

plocha_ohrady <- 40 * 100
prizniva_plocha <- (100 + 60) * 20 / 2
prizniva_plocha / plocha_ohrady

# ### Příklad 7 — Bayesova věta a pozitivní test
#
# Ve **fiktivní populaci pro početní příklad** má sledované onemocnění 0,001 % bezpříznakových osob.
# Test má senzitivitu 99,9 % a specificitu 99,5 %. Určete pravděpodobnost onemocnění u náhodně
# vybrané osoby s pozitivním výsledkem. Hodnoty bereme jako zadané parametry modelu.
#
# Senzitivita je pravděpodobnost pozitivního testu při onemocnění; specificita je pravděpodobnost
# negativního testu bez onemocnění. Bayesova věta zohledňuje také prevalenci.

prevalence <- 0.00001
senzitivita <- 0.999
specificita <- 0.995
pravdepodobnost_pozitivni <- senzitivita * prevalence +
  (1 - specificita) * (1 - prevalence)
pravdepodobnost_nemoci <- senzitivita * prevalence / pravdepodobnost_pozitivni
100 * pravdepodobnost_nemoci # výsledek v procentech

# ### Příklad 8.
# Telegrafické znaky se skládají ze signálů „tečka“, „čárka“. Je statisticky zjištěno, že se zkomolí
# 25 % sdělení „tečka“ a 20 % signálů „čárka“. Dále je známo, že signály se používají v poměru 3:2.
# Určete pravděpodobnost, že byl přijat správně signál, jestliže byl přijat signál „tečka“.

pravdepodobnost_tecka <- 3 / 5
pravdepodobnost_carka <- 2 / 5
pravdepodobnost_prijata_tecka <- 0.75 * pravdepodobnost_tecka +
  0.2 * pravdepodobnost_carka
0.75 * pravdepodobnost_tecka / pravdepodobnost_prijata_tecka

# ### Příklad 9.
# V jednom městě jezdí 85 % zelených taxíků a 15 % modrých. Svědek dopravní nehody vypověděl, že
# nehodu zavinil řidič modrého taxíku, který pak ujel. Testy provedené za obdobných světelných
# podmínek ukázaly, že svědek dobře identifikuje barvu taxíku v 80 % případů a ve 20 % případů se
# mýlí.
#  - Jaká je pravděpodobnost, že viník nehody skutečně řídil modrý taxík?
#  - Následně byl nalezen další nezávislý svědek, který rovněž tvrdí, že taxík byl modrý. Jaká je
# nyní pravděpodobnost, že viník nehody skutečně řídil modrý taxík?
#  - Ovlivní pravděpodobnost, že viník nehody skutečně řídil modrý taxík to, zda dva výše
# zmínění svědci vypovídali postupně nebo najednou?
# Předpokládáme, že zastoupení barev mezi viníky odpovídá zastoupení taxíků a že výpovědi svědků
# jsou **podmíněně nezávislé při dané skutečné barvě**.

# a) Určete pravděpodobnost modrého taxíku po jedné výpovědi.
# Bayesova věta kombinuje spolehlivost svědka a zastoupení modrých taxíků.
podil_modrych <- 0.15
spolehlivost <- 0.8
pravdepodobnost_po_jednom <- podil_modrych * spolehlivost /
  (podil_modrych * spolehlivost + (1 - podil_modrych) * (1 - spolehlivost))
pravdepodobnost_po_jednom

# b) Zohledněte druhého svědka označujícího modrou barvu.
# Při podmíněné nezávislosti násobíme věrohodnosti obou výpovědí.
pravdepodobnost_po_dvou <- podil_modrych * spolehlivost^2 /
  (podil_modrych * spolehlivost^2 + (1 - podil_modrych) * (1 - spolehlivost)^2)
pravdepodobnost_po_dvou

# c) Posuďte vliv pořadí výpovědí.
# Postupná Bayesova aktualizace dává stejný výsledek jako současné podmínění.
# Stejný výsledek získáme postupným použitím Bayesovy věty.
pravdepodobnost_postupne <- pravdepodobnost_po_jednom * spolehlivost /
  (pravdepodobnost_po_jednom * spolehlivost +
    (1 - pravdepodobnost_po_jednom) * (1 - spolehlivost))
pravdepodobnost_postupne
# Pořadí nehraje roli, pokud se svědci vzájemně neovlivňují.

# ### Příklad 10.
# Potřebujeme zjistit odpověď na určitou citlivou otázku. Jak odhadnout, kolik procent dotazovaných
# na otázku odpoví ANO a přitom všem respondentům chránit soukromí odpovědi? Jedním z řešení je tzv.
# dvojitě anonymní anketa:
#
# Necháme respondenty hodit korunou a dvojkorunou a ti, kterým padl na koruně líc napíšou na
# lísteček odpověď (ANO/NE) na citlivou otázku. Ostatní respondenti napíší, zda jim padl na
# dvojkoruně líc (ANO/NE). Jakým způsobem určíme podíl studentů, kteří na citlivou otázku odpověděli
# ANO?
#
# Předpokládejme, že respondenti byli dotazováni, zda podváděli u zkoušky. Z anketních lístků se
# zjistilo, že „ANO“ odpovědělo 120 respondentů a „NE“ odpovědělo 200 respondentů. Odhadněte podíl
# studentů, kteří podváděli u zkoušky. Předpokládejte poctivé dodržení instrukcí a nezávislé
# spravedlivé mince.

podil_ano <- 120 / (120 + 200)
odhad_podilu <- (podil_ano - 0.5 * 0.5) / 0.5
100 * odhad_podilu
# Bodový odhad činí 25 %; nejde o přesně zjištěný podíl populace.

# ### Bonus — Monty Hallův problém
#
# Za jedněmi ze tří dveří je automobil, za zbývajícími kozy. Soutěžící zvolí dveře. Moderátor zná
# polohu automobilu, vždy otevře jiné dveře s kozou a vždy nabídne změnu volby. Má-li na výběr dvě
# dveře, volí mezi nimi rovnoměrně.
#
# Při setrvání vyhrajeme právě tehdy, když první volba zasáhla automobil: pravděpodobnost je $1/3$.
# Při změně vyhrajeme právě tehdy, když první volba zasáhla kozu: pravděpodobnost je $2/3$.
#
# Ověříme i Bayesův výpočet. Zvolili jsme dveře 1 a moderátor otevřel dveře 3. Označme tento jeho
# krok $M$ a polohu ceny $D_i$. Platí
# $$P(M\mid D_1)=\tfrac12,\qquad P(M\mid D_2)=1,\qquad P(M\mid D_3)=0.$$
# Při $P(D_i)=1/3$ tedy
# $$P(D_1\mid M)=\frac{(1/2)(1/3)}{(1/2)(1/3)+1(1/3)}=\frac13,$$
# a $P(D_2\mid M)=2/3$. Změna volby zdvojnásobí šanci na výhru.

# Výsledek ověříme jednoduchou simulací. Moderátorův krok nemusíme simulovat: při změně vyhrajeme
# právě tehdy, když byla původní volba chybná.

set.seed(123)
pocet_pokusu <- 10000
cena <- sample.int(3, pocet_pokusu, replace = TRUE)
puvodni_volba <- sample.int(3, pocet_pokusu, replace = TRUE)
c(setrvani = mean(cena == puvodni_volba), zmena = mean(cena != puvodni_volba))
