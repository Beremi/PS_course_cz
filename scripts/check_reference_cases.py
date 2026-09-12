"""Numerical regression checks against independently worked course examples."""
from pathlib import Path
import nbformat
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
]
for name, code_anchor, assertions in cases:
    path = ROOT / name
    notebook = nbformat.read(path, as_version=4)
    if code_anchor:
        selected = [c for c in notebook.cells if c.cell_type == 'code' and code_anchor in c.source]
        if len(selected) != 1:
            raise ValueError(f'{name}: numerical example anchor is not unique')
        notebook.cells = selected
    notebook.cells.append(nbformat.v4.new_code_cell(assertions))
    NotebookClient(notebook, kernel_name='ir', timeout=60,
                   resources={'metadata': {'path': str(path.parent)}}).execute()
    print(f'PASS reference values: {name}')
