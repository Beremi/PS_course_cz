# Pravděpodobnost a statistika

České materiály ke cvičením z pravděpodobnosti a statistiky. Zdrojové materiály
jsou notebooky Jupyter v jazyce R; doprovodné soubory `.r` jsou jejich čitelné
exporty.

## Spuštění

[![Open in GitHub Codespaces](https://github.com/codespaces/badge.svg)](https://codespaces.new/Beremi/PS_course_cz?quickstart=1)

V GitHub Codespaces vytvořte nový Codespace pro tento repozitář. Ve VS Code s
nainstalovaným rozšířením **Dev Containers** otevřete repozitář a zvolte
**Dev Containers: Reopen in Container**. Po sestavení otevřete notebook a vpravo
nahoře vyberte kernel **R 4.5**.

Balíčky se instalují při sestavení kontejneru. Pokud správce repozitáře zapne
Codespaces prebuild, stejný krok se provede před vytvořením Codespace; při běžném
připojení se balíčky znovu neinstalují. Podrobnosti jsou v
[dokumentaci prostředí](docs/environment.md).

Volitelné rozhraní JupyterLab spustíte v terminálu:

```bash
jupyter lab --ip=0.0.0.0 --no-browser --port=8888
```

VS Code nebo Codespaces nabídne otevření přesměrovaného portu 8888. Pro běžnou
práci stačí vestavěný editor notebooků ve VS Code.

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

Další materiály:

- [mapa původu úloh](docs/source-map.md),
- [pravidla odborné a jazykové revize](docs/revision-guidelines.md),
- [návod k Jupyteru](tutorials/jupyter.ipynb),
- [podpůrné notebooky](support_files/),
- [ukázka zkoušky](zkouska_ukazka/),
- [neřešené příklady](PL_neresene.pdf).

## Kontrola a export

Z kořene repozitáře lze ověřit prostředí a strukturu notebooků:

```bash
./scripts/check-environment.sh
python3 scripts/check_notebooks.py
python3 scripts/check_language_server.py
python3 scripts/check_reference_cases.py
python3 scripts/export_notebooks.py --check
```

Poslední příkaz pouze oznámí, které exporty `.r` nejsou aktuální. Správce je
obnoví příkazem `python3 scripts/export_notebooks.py`; zdrojem pro úpravy vždy
zůstává notebook `.ipynb`.
