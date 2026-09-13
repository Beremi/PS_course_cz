# Vývojové prostředí

Kurz používá jeden reprodukovatelný Dev Container pro GitHub Codespaces i VS Code.
Obsahuje R 4.5.3, JupyterLab s IRkernel, balíčky volané v noteboocích a jazykové
nástroje pro doplňování, lint a formátování R. RStudio, Quarto a obecný tidyverse
image nejsou potřeba.

V GitHub Codespaces vytvořte Codespace pro tento repozitář. Ve VS Code použijte
**Dev Containers: Reopen in Container**; po změně Dockerfile zvolte
**Dev Containers: Rebuild Container**. Instalace probíhá při sestavení image a
při připojení k již sestavenému kontejneru se neopakuje. Pokud je pro repozitář
nakonfigurován Codespaces prebuild, sestavení proběhne před vytvořením Codespace.
V notebooku vyberte kernel **R 4.5**.

Po sestavení ověřte prostředí z kořene repozitáře:

```bash
./scripts/check-environment.sh
python3 scripts/check_language_server.py
```

Kontrola odděluje dostupnost nástrojů od matematického smoke testu. Numerický test
porovnává kombinační počet, binomickou pravděpodobnost a čtení XLSX s referencemi
při toleranci `1e-12`; současně ověřuje registraci R kernelu a non-root uživatele.
Druhá kontrola spustí R language server a ověří inicializaci, doplnění názvu funkce
i diagnostiku syntaktické chyby po otevření a změně dokumentu. Runtime knihovna
`libuv1t64`, kterou používá balíček `fs`, je proto součástí image.

Konfigurace a kontrolní skript byly ověřeny lokálním sestavením Docker image.
Toto ověření samo o sobě nepotvrzuje běh na infrastruktuře GitHub Codespaces.

Samostatný JupyterLab není nutný pro notebooky ve VS Code. V případě potřeby jej
spusťte příkazem:

```bash
jupyter lab --ip=0.0.0.0 --no-browser --port=8888
```

Port 8888 je v konfiguraci kontejneru připravený k přesměrování.

Výpočetní procesy mají `OPENBLAS_NUM_THREADS=1`, `OMP_NUM_THREADS=1` a
`MKL_NUM_THREADS=1`. Tím se v interaktivním Codespace nepřekrývá paralelismus R
s interními vlákny numerických knihoven. Kurz nepoužívá MPI ani vlastní souběžné
redukce.

Základ je zamčený na R 4.5.3 a digest vícearchitekturálního Rocker image. Rocker
pro přesnou verzi R nastavuje datovaný snapshot Posit Package Manageru; konkrétní
verze nainstalovaných R balíčků proto odpovídají tomuto snapshotu. JupyterLab a
`nbclient` jsou připnuté přímo v Dockerfile.

Strukturální kontrola notebooků a kontrola exportů do R se spouští takto:

```bash
python3 scripts/check_notebooks.py
python3 scripts/export_notebooks.py --check
```

`check_notebooks.py` ověřuje formát, jedinečné identifikátory buněk, prázdné
výstupy, absenci vložených příloh a dostupnost lokálních obrázků. Exporty `.r`
aktualizuje bez přepínače `--check` pouze správce kurzu; autoritativním zdrojem
zůstávají notebooky.

CV12 používá pro srovnání také `epiR::epi.2by2()`. Balíček epiR je součástí sestavení; jeho povinné závislosti zahrnují i prostorové a dokumentové balíčky, proto image obsahuje knihovny GDAL, GEOS, PROJ, UDUNITS a textového vykreslování. Po aktualizaci existujícího lokálního kontejneru zvolte **Dev Containers: Rebuild Container**; nový Codespaces prebuild musí vycházet z aktuálního Dockerfile.
