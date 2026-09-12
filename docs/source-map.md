# Zapracování podkladů

Ověřeno 2026-09-12. Číslování zdrojových skriptů není číslováním cílových týdnů.
Manifest zdrojového workspace (`codex-guidance/materials-manifest.json`) rozlišuje všech 59 zdrojů včetně verzí zadání a řešení; datový manifest (`codex-guidance/additional-data-manifest.json`) pocházejí z dodatečně dodaného ZIPu.

| Týden | Podklady a cílový obsah |
|---|---|
| CV1 | Doplňková kombinatorika: osm skupin kontextů (výběry, opakování, rozdělování, slova). Pravděpodobnost: jevy, obvody, karty, geometrická pravděpodobnost, podmínění, Bayesův vzorec a diagnostické tabulky. Shodné původní úlohy se neopakují. |
| CV2 | `DNV_ML`, příklady 1–2: hodinář a šest nezávislých narození; všechny podotázky včetně transformace X². |
| CV3 | `rozdeleni_DNV_ML` a `skript_4`: osm skupin příkladů, všechny podotázky; správný počet pokusů vs. neúspěchů. |
| CV4 | `SNV_ML` a varianty DOCX: dvě nové úlohy, hustota/CDF, momenty, pravděpodobnosti, kvantily a transformace. Původní úlohy zůstaly v CV4. |
| CV5 | `rozdeleni_SNV_ML`, `skript_6`: vlak, těhotenství, remise, vítr, chyba měření; opakovaná otázka chyby měření navazuje na původní příklad. Sdružená tabulka náhodného vektoru přepsaná do Markdownu. |
| CV6 | Skripty EDA, přípravy dat a analýzy proměnných: studenti, kyberbezpečnost, airquality, kapacita akumulátorů. |
| CV7 | `vyberove_charakteristiky_ML`: všech šest doplňkových úloh; explicitní předpoklady a oddělení aproximací od přesných rozdělení. |
| CV8 | `intervalove_odhady_jednovyberove_ML`, `skript_10`: IQ, hraní podle OS, diagnostika; původní úlohy až za dodatky. |
| CV9 | Jednovýběrové testy, `skript_11`: IQ a Linux. |
| CV10 | Dvouvýběrové testy, `skript_12`: OS a rehabilitace, včetně párových měření. |
| CV11 | Vícevýběrové testy, `skript_13`: OS v obou letech a meziroční změna. Doplněk `extra` vysvětluje post-hoc tabulky bez vlastního složitého algoritmu písmen. |
| CV12 | Podklady nazvané `neparametricke` a `skript_14` tematicky patří sem: kontingenční tabulky, aktivita, BMI, karty, kostky a Poissonův model. `skript_15c`: ADSL/SATELIT a rychlost. |

## Zachování a opravy

Shodné PDF/DOCX a jejich řešení nepředstavují další nové úlohy. Samotná shoda statistické metody neznamená duplicitu jiného zadání. Zdrojové R skripty zůstávají v `Materialy/` beze změn pro dohledání původu; opravená řešení jsou v noteboocích. Podmínky používaných metod vycházejí i z dokumentace R: [Wilcoxon](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/wilcox.test.html), [Kruskal–Wallis](https://www.stat.ethz.ch/R-manual/R-devel/library/stats/html/kruskal.test.html).

Příklady konkrétních oprav: hodinář má hodnoty 5–9 (převod konvence CDF nesmí posunout podporu), rozdělení slova AUTOMOBILKA zohledňuje opakovaná písmena, sdružená tabulka zachovává orientaci veličin a hodnotu 0,18, chybějící parametr není nahrazen vymyšleným přesným výsledkem, odlehlé hodnoty nejsou automaticky chybami.

## Vyřazená rozšíření bez dat

Na výslovný pokyn uživatele nebyly ponechány úlohy ze skriptů 15a/15b závislé na nedodaném `data_zkouska_vzor.xlsx`. Podobný soubor s jiným počtem záznamů nebyl použit jako náhrada. Skript 15c obsahuje úplnou agregovanou tabulku, a jeho samostatná úloha proto zůstává řešitelná bez tohoto souboru. V noteboocích nejsou podmíněně vynechávané bloky ani neověřená řešení kvůli chybějícím datům.
