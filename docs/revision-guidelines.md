# Společná pravidla revize kurzu

Platí pro všechny pracovníky a všechny lekce této revize (2026-09-12).

## Obsah a čeština
- Přečíst celé přidělené notebooky i tematické zdroje. Zachovat smysl, všechna zadání a užitečný výklad; neopravovat pouze mechanicky pravopis. Opravovat věcné chyby s evidencí.
- Používat srozumitelnou češtinu a společný hlas „určíme“, „načteme“, „ověříme“. Definovat symboly, jednotky a předpoklady před použitím. Nezahlcovat začátečníky.
- Hlavní nadpis `# Cvičení N — Téma`, hlavní sekce `##`, příklady `###`. Markdown tabulky místo obrázků textu/tabulek; matematika `$...$` a `$$...$$`.
- Po výkladu sekce `## Doplňující úlohy`, potom `## Původní ze sbírky`. Nové úlohy porovnat významově se stávajícími, nejen podle čísel. Duplicitu doložit v auditní tabulce, nepřidávat podruhé.
- U úloh s více podotázkami (písmena, čísla i nečíslované dílčí otázky) má každá podotázka vlastní code buňku. Buňka začíná českým komentářem se stručným zadáním a slovním vysvětlením konkrétního postupu. Společná data a parametry mohou mít samostatnou přípravnou buňku. Slovní odpověď bez výpočtu může být komentářová buňka; nesmí se nahrazovat umělým výpočtem. Existující průběžný výklad bez samostatných úloh není třeba mechanicky rozdělovat.
- Každá nová úloha: úplné zadání v Markdownu, krátké vysvětlení postupu, spustitelné R code buňky a interpretace. U testů uvést H0/H1, hladinu, předpoklady a správný závěr; nezaměňovat nezamítnutí a prokázání H0.
- Evidovat původ jednotlivých nových úloh (soubor a číslo/strana) v auditním přehledu, stručný zdroj také v notebooku. Nedoplňovat smyšlená data za chybějící skutečná.

## R
- Názvy proměnných česky bez diakritiky, `snake_case`: `data`, `hodnoty`, `pocet`, `prumer`, `smerodatna_odchylka`, `pravdepodobnost`, `hladina`, `vysledek`. Krátké matematické `x`, `n`, `p`, `mu`, `sigma` jsou vhodné v lokálních vzorcích. Nepoužívat `T`, `F`, `c` jako proměnné.
- Přiřazení `<-`, mezery kolem operátorů, jeden srozumitelný krok na řádek. Preferovat dosavadní `%>%`, dplyr a rstatix (uživatelovo „rstatx“). Použít základní R, je-li výraz přirozeně kratší (rozdělení, integrace, kombinatorika).
- Žádné nové frameworky, vlastní abstrakce ani sofistikovaná grafika. Základní `plot`, `hist`, `boxplot` nebo jednoduché `ggplot2`. Není třeba převádět správný jednoduchý base R do složitějšího tidyverse.
- Balíčky načíst jednou na začátku; žádné `install.packages`, síťové načítání či absolutní osobní cesty. Data relativně k adresáři notebooku; všechny soubory ověřit.
- Náhodné ukázky se `set.seed(123)`. Notebook musí běžet shora dolů v čistém kernelu. Dát pozor na pravostranné pravděpodobnosti diskrétních rozdělení a parametrizaci R, párování dat, jednostranné alternativy a rodiny post-hoc testů.
- Nevyplňovat prázdné úlohy falešným výsledkem. Úlohy mají mít funkční řešení; nejasnosti ve zdroji oznámit hlavnímu agentovi.

## Čistota a kontrola
- `outputs: []`, `execution_count: null`; žádné base64/attachments, widget metadata, dočasné buňky. Skutečné potřebné obrázky do `img/` vedle notebooku, relativní Markdown odkazy. Textové screenshoty přepsat a vizuálně ověřit.
- Zachovat R kernel metadata, validní nbformat a stabilní cell IDs. Nemazat originální zdrojové archivy ani nesouvisející změny.

## Linting

Konfigurace `.lintr` používá `%>%` v souladu s kurzem. Kontrola `object_usage` je vypnutá kvůli falešným hlášením o sloupcích uvnitř dplyr; správnost názvů ověřujeme během notebooku. Styl explicitního vs. implicitního `return` se nevynucuje. Syntaktická diagnostika a ostatní kontroly zůstávají zapnuté.

## Návaznost výkladu a přehled funkcí

Každou metodu použitou v úlohách nejprve vysvětlete v úvodní výkladové části: cíl, předpoklady, význam výsledku a konkrétní volání R. Rozlišujte průměr, medián a rozdělení; předpoklady nelze ověřit pouhým úspěšným spuštěním. Na konec výkladu před úlohy patří třísloupcová Markdown tabulka „Funkce / Používané parametry / K čemu ji použijeme“. Uvádějte funkce skutečně zavedené v daném notebooku, které se dosud neobjevily v žádném předchozím týdnu. Notebooky téhož týdne porovnávejte se stejnou historií předchozích týdnů; novou lokální definici pomocné funkce vysvětlete znovu. Započítejte spustitelné ukázky v Markdownu, nikoli pouhé odkazy na možné alternativy. Parametry ověřujte podle konkrétních volání, včetně argumentu předaného `%>%`, a podle používané verze R/balíčku. Nepřenášejte do tabulky překlepy či ignorované argumenty. U notebooku bez nových funkcí to výslovně uveďte.

Při nahrazování původní výukové funkce zachovejte stručnou zmínku o původním názvu a vztahu k novému postupu. Porovnávejte proti výchozí revizi kurzu; odlišujte změnu rozhraní od odstranění statistické metody a ověřujte rozdílné výchozí parametry. Přehled prvního porovnání je v `docs/original-function-review.md`.
