# Návaznost výkladu a úloh

Ověřeno 2026-09-13. Všech 20 R notebooků má přehled nových funkcí s používanými argumenty a účelem. Funkce se porovnávají kumulativně proti předchozím týdnům; nové lokální definice jsou vysvětlené zvlášť. Přehled zavádění zachycuje [function-progression.json](function-progression.json).

| Cvičení | Doplněný výklad |
| --- | --- |
| CV1 | Kombinatorické modely, doplněk, inkluze a exkluze, symetrie, systémy, geometrická pravděpodobnost a diagnostické ukazatele. |
| CV2 | Skoky distribuční funkce, transformace a slučování pravděpodobností. |
| CV3 | Volba diskrétního modelu, pravé chvosty, podmínění a diskrétní kvantily. |
| CV4 | Normalizace hustoty, momenty, podmínění, transformace a numerická integrace. |
| CV5 | Sdružené a podmíněné rozdělení, kovariance, korelace a použití spojitých modelů. |
| CV6 | Tvar dat, odlehlé hodnoty, popisná diagnostika a simulace. |
| CV7 | Výběrové charakteristiky a jejich rozdělení. |
| CV8 | Intervaly při známém rozptylu, rozsah výběru a diagnostické ukazatele s intervaly. |
| CV9 | Test průměru ze souhrnných údajů, rozptyl, směrodatná odchylka a binomický podíl. |
| CV10 | Párové průměry, dvě pravděpodobnosti a intervaly jejich rozdílu. |
| CV11 | Klasická a Welchova ANOVA, Tukeyho a Gamesův–Howellův postup, Kruskalův–Wallisův a Dunnův test. |
| CV12 | Četnosti, vztahy v kontingenční tabulce, riziko a šance, simulovaná p-hodnota. |
| Ukázka zkoušky | Interval mediánu z pořadových statistik a rezidua ANOVY. |

Tabulky jsou za výkladem před úlohami. Úvod do R obsahuje průběžné ukázky a přehled uzavírá celý notebook. Pomocné notebooky uvádějí doplňkové funkce oproti CV1–CV12.

## Odborné opravy při revizi

- CV5: kvantil exponenciálního rozdělení nyní explicitně používá `rate = lambda`.
- CV7: komentář u `pf()` označuje distribuční funkci.
- CV8–CV10: řešení otázek o průměru skutečně odhadují nebo testují průměr; intervaly a testy mediánu jsou oddělené. U šikmých dat je uveden přibližný charakter parametrického postupu. Opraven překlep `alternative` a odstraněn ignorovaný argument `conf.int` ze `SIGN.test()`.
- CV11: králičí data zůstávají úplná včetně odlehlé hodnoty; pořadový test je interpretován jako porovnání rozdělení. Opraveny zkopírované odkazy na data u trombinového času a zlata. Diagnostické testy nejsou automatickým přepínačem mezi metodami.

## Ověření

Všech 21 notebooků bylo spuštěno v samostatných čistých kernelech. Po závěrečných opravách byly CV8 a CV11 spuštěny znovu. Čisté zdroje prošly strukturální kontrolou, R exporty kontrolou synchronizace a syntaxe; nezávislé reference CV2/CV5 souhlasí. HTML tabulky mají tři sloupce; reprezentativní přehledy CV6 a CV11 byly zkontrolovány i vizuálně. [Protokol](validation.json) obsahuje stav a otisky zdrojů.

Výklad metod byl porovnán také s dokumentací [Welchovy ANOVY v R](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/oneway.test.html) a [Gamesova–Howellova postupu v rstatix](https://rpkgs.datanovia.com/rstatix/reference/games_howell_test.html). Samotné spuštění není důkazem platnosti statistických předpokladů.
