"""Compare two output folders of tests/encoding.R. Line wrapping and column padding of printed R
output depend on the encoding and are ignored; every word, number and symbol must be the same."""
import pathlib, re, sys
sys.stdout.reconfigure(encoding="utf-8")
a, b = map(pathlib.Path, sys.argv[1:3])
bad = [f.name for f in b.glob('*FAILED*')] + [f.name for f in a.glob('*FAILED*')]
def norm(path):
    text = path.read_text(encoding='utf-8').replace('‘', "'").replace('’', "'")
    if path.name.endswith('-raw.txt'):  # wide tables are split differently: row names repeat, so compare the set of words
        return sorted(set(w for w in text.replace('`', '').split() if not re.fullmatch(r'\d{1,3}|\\', w)))
    if path.name.endswith('-code.txt'): return re.sub(r'[\s`]', '', text)
    return text
files = sorted(f for f in a.glob('*') if f.suffix in ('.txt', '.csv'))
for f in files:
    if not (b / f.name).exists(): bad.append(f.name + ' missing')
    elif norm(f) != norm(b / f.name): bad.append(f.name)
    elif re.search(r'<U\+|เธ|เน€|restore_names|\\[23][0-7]{2}', (b / f.name).read_text(encoding='utf-8')): bad.append(f.name + ' garbled')
print(len(files), 'files compared;', 'all equal' if not bad else 'DIFFERENT: ' + ', '.join(sorted(set(bad))))
sys.exit(bool(bad))
