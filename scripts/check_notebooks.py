#!/usr/bin/env python3
import argparse, json, re, sys
from pathlib import Path
from urllib.parse import unquote
import nbformat

SKIP={'.git','.ipynb_checkpoints','.tmp'}
ROOT=Path(__file__).resolve().parents[1]

def check(path):
    errors=[]; warnings=[]; packages=set(); ids=[]; seen=set()
    try:
        raw_nb=json.loads(path.read_text(encoding='utf-8'))
        nbformat.validate(raw_nb)
        nb=nbformat.from_dict(raw_nb)
    except Exception as e: return ['nbformat: '+str(e)],[],packages
    if 'widgets' in nb.get('metadata', {}): errors.append('notebook widget metadata')
    if nb.nbformat >= 4:
        for i,c in enumerate(nb.cells):
            cid=c.get('id')
            if nb.nbformat_minor >= 5 and not cid: errors.append(f'cell {i}: missing id')
            if cid:
                if cid in seen: errors.append(f'cell {i}: duplicate id {cid}')
                seen.add(cid); ids.append(cid)
            if c.cell_type=='code':
                if c.execution_count is not None: errors.append(f'cell {i}: execution_count is not null')
                if c.outputs: errors.append(f'cell {i}: outputs not empty')
                s=c.source if isinstance(c.source,str) else ''.join(c.source)
                packages.update(re.findall(r'(?:library|require)\s*\(\s*["\']?([A-Za-z][\w.]*)',s))
                packages.update(re.findall(r'\b([A-Za-z][\w.]*)::', s))
                if re.search(r'install\.packages\s*\(|(?:https?|ftp)://',s): warnings.append(f'cell {i}: install/network source')
                if re.search(r'/(?:home|Users|mnt/c)/[^\s"\']+',s): warnings.append(f'cell {i}: absolute personal path')
            if 'attachments' in c: errors.append(f'cell {i}: attachments present')
            raw=json.dumps(c,ensure_ascii=False)
            if 'data:image/' in raw or 'base64,' in raw: errors.append(f'cell {i}: embedded base64 data')
            if 'widgets' in raw: errors.append(f'cell {i}: widget metadata')
            if c.cell_type=='markdown':
                s=c.source if isinstance(c.source,str) else ''.join(c.source)
                for m in re.finditer(r'!\[[^]]*\]\(([^)]+)\)',s):
                    ref=unquote(m.group(1).split('#',1)[0])
                    if re.match(r'^[A-Za-z][A-Za-z0-9+.-]*:',ref): continue
                    if not (path.parent/ref).exists(): errors.append(f'cell {i}: missing image {ref}')
                if s.count('```')%2: errors.append(f'cell {i}: dangling Markdown fence')
    return errors,warnings,packages

def main():
    ap=argparse.ArgumentParser(); ap.add_argument('--report',type=Path); args=ap.parse_args()
    files=sorted(p for p in ROOT.rglob('*.ipynb') if not any(x.startswith('.') for x in p.relative_to(ROOT).parts))
    result={'root':str(ROOT),'notebooks':[],'summary':{}}
    for p in files:
        e,w,pk=check(p); result['notebooks'].append({'path':str(p.relative_to(ROOT)),'errors':e,'warnings':w,'packages':sorted(pk)})
    result['summary']={'notebooks':len(files),'errors':sum(len(x['errors']) for x in result['notebooks']),'warnings':sum(len(x['warnings']) for x in result['notebooks']),'packages':sorted({p for x in result['notebooks'] for p in x['packages']})}
    out=json.dumps(result,ensure_ascii=False,indent=2)
    if args.report: args.report.write_text(out+'\n',encoding='utf8')
    print(json.dumps(result['summary'],ensure_ascii=False)); return 1 if result['summary']['errors'] else 0
if __name__=='__main__': sys.exit(main())
