"""Export R notebooks to readable R scripts; notebook sources remain authoritative."""
import argparse
import json
import textwrap
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

def export(check=False):
    changed = []
    for notebook in sorted(ROOT.glob('CV*/**/*.ipynb')):
        content = json.loads(notebook.read_text(encoding='utf-8'))
        if content.get('metadata', {}).get('kernelspec', {}).get('language', '').lower() != 'r':
            continue
        parts = ['# Generováno z ' + str(notebook.relative_to(ROOT)) + '. Upravujte zdrojový notebook.\n']
        for cell in content['cells']:
            source = ''.join(cell.get('source', []))
            if cell['cell_type'] == 'markdown':
                comment_lines = []
                for line in source.splitlines():
                    if not line.strip():
                        comment_lines.append('#')
                    else:
                        comment_lines.extend('# ' + item for item in textwrap.wrap(
                            line, width=98, break_long_words=False, break_on_hyphens=False))
                parts.append('\n'.join(comment_lines))
            elif cell['cell_type'] == 'code':
                parts.append(source.rstrip())
        text = '\n\n'.join(parts).rstrip() + '\n'
        destination = notebook.with_suffix('.r')
        if not destination.exists() or destination.read_text(encoding='utf-8') != text:
            changed.append(str(destination.relative_to(ROOT)))
            if not check:
                destination.write_text(text, encoding='utf-8')
    return changed

if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--check', action='store_true')
    arguments = parser.parse_args()
    changed = export(arguments.check)
    print(('Neaktuální: ' if arguments.check else 'Aktualizováno: ') + str(len(changed)))
    if arguments.check and changed:
        print('\n'.join(changed))
        raise SystemExit(1)
