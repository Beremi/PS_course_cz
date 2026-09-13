"""Numerical regression checks against independently worked course examples."""
from pathlib import Path
import nbformat
import re
from nbclient import NotebookClient

ROOT = Path(__file__).resolve().parents[1]
cases = [
    ('CV2/DNV.ipynb', 'hodnoty <- 5:9', '''
stopifnot(identical(hodnoty, 5:9),
          abs(stredni_hodnota - 7) < 1e-12,
          abs(rozptyl - 1.2) < 1e-12,
          sum(pravdepodobnosti[hodnoty == 10]) == 0,
          abs(sum(pravdepodobnosti[hodnoty >= 7]) - 0.7) < 1e-12)
'''),
    ('CV5/nahodny_vektor.ipynb', None, '''
stopifnot(abs(pravdepodobnosti['3', '5'] - 0.18) < 1e-12,
          abs(distribucni_funkce(2.8, 7.1) - 0.42) < 1e-12,
          abs(stredni_hodnota_x - 4.9) < 1e-12,
          abs(stredni_hodnota_y - 2.72) < 1e-12,
          abs(rozptyl_x - 2.27) < 1e-12,
          abs(rozptyl_y - 1.1616) < 1e-12,
          abs(kovariance + 1.048) < 1e-12,
          abs(sum(x * p_x_podminene_y['2', ]) - 5.4) < 1e-12)
'''),
    ('CV12/testy_dobre_shody_analyza_zavislosti.ipynb', None, '''
# Compare two independently implemented estimators on the same cohort counts.
primo <- rr_or_2x2(kont_tab)
stopifnot(nrow(wald_epir) == 2,
          abs(primo$odhad[1] - (171 / 3435) / (117 / 4437)) < 1e-12,
          abs(primo$odhad[2] - 171 * 4320 / (3264 * 117)) < 1e-12,
          isTRUE(all.equal(as.matrix(primo[, 2:4]),
                           as.matrix(wald_epir[, c("est", "lower", "upper")]),
                           check.attributes = FALSE, tolerance = 1e-12)))
'''),
]
for name, code_anchor, assertions in cases:
    path = ROOT / name
    notebook = nbformat.read(path, as_version=4)
    if code_anchor:
        matches = [i for i, cell in enumerate(notebook.cells)
                   if cell.cell_type == 'code' and code_anchor in cell.source]
        if len(matches) != 1:
            raise ValueError(f'{name}: numerical example anchor is not unique')
        # A solution may span one cell per subquestion. Include its preparation
        # and all parts up to the next exercise, together with earlier setup.
        start = matches[0]
        end = next((i for i in range(start + 1, len(notebook.cells))
                    if notebook.cells[i].cell_type == 'markdown'
                    and re.search(r'^#{1,3} ', notebook.cells[i].source, re.MULTILINE)),
                   len(notebook.cells))
        notebook.cells = [c for c in notebook.cells[:end] if c.cell_type == 'code']
    notebook.cells.append(nbformat.v4.new_code_cell(assertions))
    NotebookClient(notebook, kernel_name='ir', timeout=60,
                   resources={'metadata': {'path': str(path.parent)}}).execute()
    print(f'PASS reference values: {name}')
