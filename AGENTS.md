# Pokyny pro kurz

České výukové notebooky R pro CV1–CV12. Při revizích čtěte `docs/revision-guidelines.md` a `docs/source-map.md`; prostředí popisuje `docs/environment.md`.

Notebook je autoritativní zdroj. R skripty generujte pomocí `python scripts/export_notebooks.py`; neupravujte je nezávisle. Před dokončením spusťte strukturální kontrolu, relevantní notebooky od čistého kernelu a kontrolu exportů. Neuchovávejte uložené výstupy, execution counts ani vložené base64 přílohy. Obrázky potřebné pro zadání patří do sousedního `img/`; tabulky a text pište v Markdownu.

Zachovejte původní úlohy pod „Původní ze sbírky“, nové zařazujte po výkladu. Nestačí opravit jen doplňky: revidujte také původní definice, předpoklady, komentáře a interpretace. Nevydávejte spuštění bez chyby za ověření matematického významu. Při chybějících datech explicitně popište neověřené výsledky; nenahrazujte data jiným souborem bez doložení shody.

Používejte jednoduché base R, dplyr a rstatix; české názvy bez diakritiky v `snake_case`, matematické x/n/p jsou v lokálních vzorcích vhodné. Odlehlé hodnoty neodstraňujte automaticky. Nezamítnutí hypotézy není její prokázání. Žádná instalace balíčků při běhu notebooku.
