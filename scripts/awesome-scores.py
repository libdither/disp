#!/usr/bin/env python
"""research/awesome-langs/_SCORES.md is the source of every score; this recomputes and propagates it.

  python scripts/awesome-scores.py            report: each axis ranked, symbol changes, ahead-of-disp sets, open cells
  python scripts/awesome-scores.py --write    also rewrite the % column in _SCORES.md and copy score, clause
                                              values and why into every write-up's scorecard, the master table
                                              cells, and disp's table in _AXES.md

A clause is 0, ½ or 1 (suffix † = from general knowledge, ? = open, scored 0; — = does not apply,
left out of the mean); an axis is the weighted mean of its three or four clauses, the weights read from
a `Weights: 40 · 30 · 30` line under the axis header (relative; a — clause drops out and the rest
renormalize; equal weights if the line is missing); the symbol is ✗ below 25, ◐ to 79, ✅ from 80;
bold in the master table means a higher percentage than disp's theoretical row.

disp has two rows per axis: `disp (theoretical)` (what the design's arguments reach) and `disp (today)` (what the repo has as
of the commit named in _SCORES.md); they go to the "Where disp could get, in theory" and "Where disp is today" tables in
_AXES.md.
"""
import re, sys, pathlib

D = pathlib.Path(__file__).resolve().parent.parent / 'research' / 'awesome-langs'
AXES = ['G1', 'G2', 'G3', 'G4', 'G5']
VAL = {'1': 1.0, '½': 0.5, '0': 0.0, '?': 0.0, '—': None}
SUP = 'ᵃᵇᶜᵈᵉᶠᵍʰⁱʲᵏˡᵐⁿᵒᵖʳˢᵗᵘᵛʷˣʸᶻ'
ROW = re.compile(r'^\| (G[1-5]) [^|]*\|')
WEIGHTS = {}  # axis -> relative clause weights, filled by scores()
GOAL, TODAY = 'disp (theoretical)', 'disp (today)'
DISP_SECTION = {GOAL: 'Where disp could get, in theory', TODAY: 'Where disp is today'}

def symbol(pct):
    return '✗' if pct < 25 else '◐' if pct < 80 else '✅'

def clean(name):
    return name.replace('\\', '').strip()

def master():
    """name -> (file, {axis: (symbol, ahead)}, line index) from the master table."""
    out, lines = {}, (D / 'AWESOME-LANGS.md').read_text().split('\n')
    for i, line in enumerate(lines):
        m = re.match(r'^\| \[\*\*(.+?)\*\*(.*?)\]\((.+?\.md)\) \|', line)
        if not m: continue
        cells = [c.strip() for c in line.split('|')[2:7]]
        row = {}
        for ax, cell in zip(AXES, cells):
            sym = next((ch for ch in cell.replace('**', '') if ch in '✅◐✗'), None)
            row[ax] = (sym, '**' in cell)
        out[clean(m.group(1) + m.group(2))] = (m.group(3), row, i)
    return out, lines

def section_span(lines, title):
    """(start, end) line indices of `## title`, the whole file when title is None."""
    if title is None: return 0, len(lines)
    start = next(i for i, l in enumerate(lines) if l.strip() == f'## {title}')
    end = next((i for i in range(start + 1, len(lines)) if lines[i].startswith('## ')), len(lines))
    return start, end

def disp_symbols():
    out, lines = {}, (D / '_AXES.md').read_text().split('\n')
    start, end = section_span(lines, DISP_SECTION[GOAL])
    for line in lines[start:end]:
        m = ROW.match(line)
        if m: out[m.group(1)] = (next(ch for ch in line.split('|')[2] if ch in '✅◐✗'), False)
    return out

def scores():
    """axis -> rows of dict(name, vals, pct, prov, knowledge, why, line); plus the file's lines."""
    lines = (D / '_SCORES.md').read_text().split('\n')
    out, ax = {}, None
    for i, line in enumerate(lines):
        m = re.match(r'^## (G[1-5] )?', line)
        if m and line.startswith('## '):
            ax = m.group(1).strip() if m.group(1) else None
            if ax: out[ax] = []
            continue
        w = re.match(r'^Weights?:\s*(.+?)\s*$', line)
        if ax and w: WEIGHTS[ax] = [float(x) for x in re.split(r'\s*[·,]\s*|\s+', w.group(1)) if x]; continue
        if ax and line.startswith('| ') and not line.startswith('| Project') and not line.startswith('|---'):
            cells = [c.strip() for c in line.split('|')[1:-1]]
            if len(cells) < 6: continue
            name, vals, why = cells[0], cells[1:-2], cells[-1]
            bases = []
            for v in vals:
                # `½(route)` names the half-credit condition taken; a bare ½ is not allowed
                cm = re.match(r'^(1|½|0|\?|—)(?:\(([^)]+)\))?†?$', v)
                if not cm: sys.exit(f'{ax} {name}: bad clause value {v!r}')
                if cm.group(1) == '½' and not cm.group(2): sys.exit(f'{ax} {name}: ½ without a route tag in {v!r} — write ½(route)')
                bases.append(cm.group(1))
            ws = WEIGHTS.get(ax) or [1.0] * len(bases)
            if len(ws) != len(bases): sys.exit(f'{ax} {name}: {len(bases)} clauses but {len(ws)} weights')
            xs = [(VAL[b], w) for b, w in zip(bases, ws) if VAL[b] is not None]
            pct = round(sum(v * w for v, w in xs) / sum(w for _, w in xs) * 100) if xs else 0
            out[ax].append(dict(name=name, vals=vals, pct=pct, prov=any('?' in v for v in vals),
                                knowledge=any('†' in v for v in vals), why=why, line=i))
    return out, lines

def pct_text(r):
    return f"{r['pct']}%{'?' if r['prov'] else ''}"

def rewrite_scorecard(path, by_axis, section=None):
    """Score cell ← `sym pct (tag)`, a Clauses column ← `a · b · c — why`; header and rule grow a column."""
    lines = path.read_text().split('\n')
    first = None
    start, end = section_span(lines, section)
    for i in range(start, end):
        line = lines[i]
        m = ROW.match(line)
        if not m or m.group(1) not in by_axis: continue
        first = i if first is None else first
        cells = [c.strip() for c in line.split('|')[1:-1]]
        r = by_axis[m.group(1)]
        tag = re.search(r'\(([^)]+)\)\s*$', cells[1])
        cells[1] = f"{symbol(r['pct'])} {pct_text(r)}" + (f" ({tag.group(1)})" if tag else '')
        clauses = f"{' · '.join(r['vals'])} — {r['why']}"
        if len(cells) >= 4: cells[3] = clauses
        else: cells.append(clauses)
        lines[i] = '| ' + ' | '.join(cells) + ' |'
    if first is None: return False
    head, rule = first - 2, first - 1
    if lines[head].count('|') == 4: lines[head] = lines[head].rstrip() + ' Clauses |'
    if lines[rule].count('|') == 4: lines[rule] = lines[rule].rstrip() + '---|'
    path.write_text('\n'.join(lines))
    return True

def check_history(sc, today_sha):
    """Validate _HISTORY.md clause strings and verify its final row matches disp (today)."""
    path = D / '_HISTORY.md'
    if not path.exists(): return
    rows = []
    for line in path.read_text().split('\n'):
        if not re.match(r'^\| \d{4}-\d{2}-\d{2} \|', line): continue
        cells = [c.strip() for c in line.split('|')[1:-1]]
        if len(cells) < 9: sys.exit(f'_HISTORY.md: short row {line!r}')
        date, commit_cell, title = cells[0], cells[1], cells[2]
        cm_sha = re.match(r'^`([0-9a-f]+)`$', commit_cell)
        if not cm_sha: sys.exit(f'_HISTORY.md ({date}): commit must be backticked hex, got {commit_cell!r}')
        per_axis = {}
        for ax, raw in zip(AXES, cells[3:8]):
            vals = [v.strip() for v in raw.split('·')]
            ws = WEIGHTS.get(ax) or [1.0] * len(vals)
            if len(vals) != len(ws): sys.exit(f'_HISTORY.md ({date}) {ax}: {len(vals)} clauses but {len(ws)} weights')
            for v in vals:
                cm = re.match(r'^(1|½|0|\?|—)(?:\(([^)]+)\))?†?$', v)
                if not cm: sys.exit(f'_HISTORY.md ({date}) {ax}: bad clause value {v!r}')
                if cm.group(1) == '½' and not cm.group(2): sys.exit(f'_HISTORY.md ({date}) {ax}: ½ without route tag in {v!r}')
            per_axis[ax] = vals
        rows.append((date, cm_sha.group(1), title, per_axis))
    if not rows: sys.exit('_HISTORY.md: no milestone rows found')
    last_date, last_sha, _, last_axes = rows[-1]
    if last_sha != today_sha:
        sys.exit(f'_HISTORY.md: final commit {last_sha} ({last_date}) != disp (today) commit {today_sha} in _SCORES.md')
    for ax in AXES:
        want = next(r['vals'] for r in sc[ax] if r['name'] == TODAY)
        if last_axes[ax] != want:
            sys.exit(f'_HISTORY.md: final row {ax} {last_axes[ax]} != disp (today) {want} in _SCORES.md')

def main():
    sc, lines = scores()
    sha = re.search(r'as of commit `([0-9a-f]+)`', '\n'.join(lines)).group(1)
    check_history(sc, sha)
    ms, mlines = master()
    disp_pct = {ax: next(r['pct'] for r in rows if r['name'] == GOAL) for ax, rows in sc.items()}
    if '--write' in sys.argv:
        # 1. the % column of _SCORES.md
        for rows in sc.values():
            for r in rows:
                cells = lines[r['line']].split('|')
                cells[-3] = f" {r['pct']}{'?' if r['prov'] else ''} "
                lines[r['line']] = '|'.join(cells)
        (D / '_SCORES.md').write_text('\n'.join(lines))
        # 2. each write-up's scorecard, and disp's table in _AXES.md
        by_name = {}
        for ax, rows in sc.items():
            for r in rows: by_name.setdefault(r['name'], {})[ax] = r
        touched = []
        for name, by_axis in by_name.items():
            if name in DISP_SECTION:
                if rewrite_scorecard(D / '_AXES.md', by_axis, DISP_SECTION[name]): touched.append(f'_AXES.md ({name})')
            elif name in ms and rewrite_scorecard(D / ms[name][0], by_axis): touched.append(ms[name][0])
        # 3. master table cells: symbol, percent, bold when ahead; superscripts kept
        for name, (file, row, i) in ms.items():
            if name not in by_name: continue
            cells = mlines[i].split('|')
            for k, ax in enumerate(AXES):
                r = by_name[name].get(ax)
                if not r: continue
                sup = ''.join(ch for ch in cells[2 + k] if ch in SUP)
                text = f"{symbol(r['pct'])} {pct_text(r)}"
                cells[2 + k] = f" {'**' + text + '**' if r['pct'] > disp_pct[ax] else text}{sup} "
            mlines[i] = '|'.join(cells)
        # disp's two rows in the master table: `| *disp theoretical* |` and `| *disp today* |`
        for i, line in enumerate(mlines):
            m = re.match(r'^\| \*disp (theoretical|today)\* \|', line)
            if not m: continue
            row, cells = by_name[GOAL if m.group(1) == 'theoretical' else TODAY], line.split('|')
            for k, ax in enumerate(AXES): cells[2 + k] = f" {symbol(row[ax]['pct'])} {pct_text(row[ax])} "
            mlines[i] = '|'.join(cells)
        # the commit disp's today row was checked at: _SCORES.md names it, the other two copy it
        sha = re.search(r'as of commit `([0-9a-f]+)`', '\n'.join(lines)).group(1)
        mlines = re.sub(r'(as of `)[0-9a-f]+(`)', rf'\g<1>{sha}\2', '\n'.join(mlines)).split('\n')
        axes = D / '_AXES.md'
        axes.write_text(re.sub(r'(as of commit `)[0-9a-f]+(`)', rf'\g<1>{sha}\2', axes.read_text()))
        (D / 'AWESOME-LANGS.md').write_text('\n'.join(mlines))
        print(f"written: _SCORES.md, AWESOME-LANGS.md, {len(touched)} scorecards ({', '.join(touched)})")
        ms, _ = master()
    old = {n: row for n, (f, row, i) in ms.items()}
    old[GOAL] = disp_symbols()
    flips, ahead_changes, open_cells, knowledge = [], [], [], []
    for ax, rows in sc.items():
        today = next(r['pct'] for r in rows if r['name'] == TODAY)
        print(f"\n== {ax}  (disp theoretical {disp_pct[ax]}, today {today}; weights {' · '.join(str(int(w)) for w in WEIGHTS.get(ax, []))})")
        for r in sorted(rows, key=lambda r: -r['pct']):
            m = old.get(clean(r['name']), {}).get(ax, (None, False))
            sym, ahead = symbol(r['pct']), r['pct'] > disp_pct[ax]
            flag = ''
            if m[0] and m[0] != sym: flag += f'  flip {m[0]}→{sym}'; flips.append((ax, r['name'], m[0], sym, r['pct']))
            if r['name'] not in DISP_SECTION and ahead != m[1]:
                flag += '  ahead' if ahead else '  no longer ahead'; ahead_changes.append((ax, r['name'], ahead))
            if r['prov']: flag += '  ?'; open_cells.append((ax, r['name']))
            if r['knowledge']: flag += '  †'; knowledge.append((ax, r['name']))
            print(f"  {r['pct']:>3}{'?' if r['prov'] else ' '} {sym} {r['name']:<32} {' '.join(r['vals']):<9}{flag}")
    total = sum(len(v) for v in sc.values())
    print(f"\n== summary: {total} cells · {len(flips)} symbol changes vs the files · {len(ahead_changes)} ahead changes · "
          f"{len(open_cells)} open (?) · {len(knowledge)} from knowledge (†)")
    for ax, n, a, b, p in flips: print(f"  flip  {ax} {n}: {a} → {b} ({p})")
    for ax, n, a in ahead_changes: print(f"  ahead {ax} {n}: {'now ahead of disp' if a else 'no longer ahead'}")
    for ax, n in open_cells: print(f"  open  {ax} {n}")

if __name__ == '__main__':
    main()
