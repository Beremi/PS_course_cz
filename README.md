# Pravděpodobnost a statistika

Materiály ke cvičením obsahují český výklad, zadání a řešení v jazyce R. Vyberte si příslušný týden v přehledu níže. Notebooky `.ipynb` umožňují spouštět výpočty a upravovat je; soubory `.r` obsahují stejný kód s komentáři.

## Jak začít

### V prohlížeči přes GitHub Codespaces

[![Open in GitHub Codespaces](https://github.com/codespaces/badge.svg)](https://codespaces.new/Beremi/PS_course_cz?quickstart=1)

1. Přihlaste se na GitHub a tlačítkem výše vytvořte Codespace.
2. Počkejte, až se připraví prostředí. R i potřebné balíčky jsou součástí kontejneru.
3. Otevřete notebook pro dané cvičení a vpravo nahoře vyberte kernel **R 4.5**.
4. Spouštějte buňky postupně shora dolů pomocí **Shift+Enter**. Tlačítko **Run All** spustí celý notebook.

### Ve VS Code na vlastním počítači

Potřebujete VS Code, běžící Docker a rozšíření **Dev Containers**. Stáhněte nebo naklonujte tento repozitář, otevřete jeho složku ve VS Code a zvolte **Dev Containers: Reopen in Container**. Po přípravě prostředí otevřete notebook a vyberte kernel **R 4.5** stejně jako v Codespaces.

## Jak pracovat s úlohami

Nejprve projděte výklad a vyzkoušejte ukázky. Doplňující úlohy následují po výkladu; část **Původní ze sbírky** najdete na konci. Zkuste úlohu nejdříve vyřešit sami a poté porovnejte postup s řešením.

U vícedílných úloh má každá podotázka vlastní buňku. Úvodní komentář shrnuje zadání a vysvětluje výpočet. Přípravnou buňku s načtením dat spusťte před řešením jednotlivých částí. Datové soubory ponechte na původních místech, aby fungovaly relativní cesty.

Pokud se výsledek liší po spouštění buněk v různém pořadí, restartujte kernel a použijte **Run All**. Podrobnější ovládání najdete v [návodu k notebookům](tutorials/jupyter.ipynb).

## Obsah kurzu

| Cvičení | Téma | Notebooky |
|---|---|---|
| 1 | Úvod do R, kombinatorika a pravděpodobnost | [Úvod do R](CV1/uvod_R.ipynb), [kombinatorika](CV1/kombinatorika.ipynb), [pravděpodobnost](CV1/pravdepodobnost.ipynb), [úlohy ze sbírky](CV1/cv_ulohy_ze_sbirky/cv1_sbirka.ipynb) |
| 2 | Diskrétní náhodná veličina | [DNV](CV2/DNV.ipynb) |
| 3 | Vybraná diskrétní rozdělení | [rozdělení DNV](CV3/vybrana_rozd_DNV.ipynb) |
| 4 | Spojitá náhodná veličina | [SNV](CV4/SNV.ipynb) |
| 5 | Náhodný vektor a vybraná spojitá rozdělení | [náhodný vektor](CV5/nahodny_vektor.ipynb), [rozdělení SNV](CV5/vybrana_rozd_SNV.ipynb) |
| 6 | Explorační analýza dat | [explorační analýza](CV6/exploracni_analyza.ipynb) |
| 7 | Výběrové charakteristiky | [výběrové charakteristiky](CV7/vyberove_charakteristiky.ipynb) |
| 8 | Bodové a intervalové odhady | [odhady](CV8/uvod_do_teorie_odhadu.ipynb) |
| 9 | Jednovýběrové testy hypotéz | [testování hypotéz](CV9/testovani_hypotez.ipynb) |
| 10 | Dvouvýběrové a párové testy | [dvouvýběrové testy](CV10/dvou_vyberove_testy.ipynb) |
| 11 | Porovnání více výběrů | [vícevýběrové testy](CV11/vicevyberove_testy.ipynb), [post-hoc rozšíření](CV11/extra.ipynb) |
| 12 | Testy dobré shody a kategoriální data | [dobrá shoda a závislost](CV12/testy_dobre_shody_analyza_zavislosti.ipynb) |

## Další materiály

- [Materiály Martiny Litschmannové a společné podklady podle týdnů](docs/source-map.md)
- [Ukázková zkouška s řešením](zkouska_ukazka/raw_reseni.ipynb)
- [Příklady k samostatnému procvičení](PL_neresene.pdf)
