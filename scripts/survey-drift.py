#!/usr/bin/env python
"""Batch drift-checker and epistemic coverage audit for research/awesome-langs/.

Usage:
  python scripts/survey-drift.py                 # online: query GitHub API, rank drifted repos
  python scripts/survey-drift.py --offline       # offline: epistemic coverage audit (no network)
  python scripts/survey-drift.py --json          # JSON output (online or --offline)
  python scripts/survey-drift.py vine vx         # filter to specific write-up slugs
"""
from __future__ import annotations

import argparse
import concurrent.futures
import datetime as dt
import json
import os
import pathlib
import re
import subprocess
import sys
import urllib.error
import urllib.parse
import urllib.request

ROOT = pathlib.Path(__file__).resolve().parent.parent
DIR = ROOT / 'research' / 'awesome-langs'
EXCLUDED = {'AWESOME-LANGS.md', 'graveyard.md'}
AXES = ('G1', 'G2', 'G3', 'G4', 'G5')

GH_REPO_RE = re.compile(r'https?://github\.com/([A-Za-z0-9_.-]+)/([A-Za-z0-9_.-]+?)(?=[/#?)\s,;`\]\.]|$)')
MD_LINK_RE = re.compile(r'\[[^\]]+\]\((https?://[^)\s]+)\)')
PINNED_URL_RE = re.compile(r'https?://github\.com/([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+)/(?:blob|tree|commit)/([0-9a-f]{7,40})\b')
DATE_RE = re.compile(r'\b(20\d{2}-\d{2}-\d{2})\b')


def clean_name(name: str) -> str:
    return name.replace('\\', '').strip()


def load_master_map() -> dict[str, str]:
    """Map write-up filename -> master-table project name."""
    out: dict[str, str] = {}
    for line in (DIR / 'AWESOME-LANGS.md').read_text().splitlines():
        m = re.match(r'^\| \[\*\*(.+?)\*\*(.*?)\]\((.+?\.md)\) \|', line)
        if m:
            out[m.group(3)] = clean_name(m.group(1) + m.group(2))
    return out


def load_score_flags() -> dict[str, dict[str, int]]:
    """Map project name -> counts of † and ? clause cells in _SCORES.md (G1–G5 + unscored)."""
    counts: dict[str, dict[str, int]] = {}
    ax: str | None = None
    for line in (DIR / '_SCORES.md').read_text().splitlines():
        if line.startswith('## '):
            m = re.match(r'^## (G[1-5])\b', line)
            ax = m.group(1) if m else ('Approach' if 'Approach' in line else None)
            continue
        if not ax or not line.startswith('| ') or line.startswith('| Project') or line.startswith('|---'):
            continue
        cells = [c.strip() for c in line.split('|')[1:-1]]
        if len(cells) < 5:
            continue
        name = clean_name(cells[0])
        vals = cells[1:-2] if ax in AXES else cells[1:]
        rec = counts.setdefault(name, {'dagger_cells': 0, 'open_cells': 0, 'dagger_axes': 0, 'open_axes': 0, 'approach_daggers': 0})
        d = sum(1 for v in vals if '†' in v)
        q = sum(1 for v in vals if '?' in v)
        if ax in AXES:
            rec['dagger_cells'] += d
            rec['open_cells'] += q
            if d:
                rec['dagger_axes'] += 1
            if q:
                rec['open_axes'] += 1
        else:
            rec['approach_daggers'] += d
    return counts


def header_text(text: str) -> str:
    """Everything before the first `## ` heading (metadata lines and cluster repo tables)."""
    m = re.search(r'^## ', text, re.M)
    return text[:m.start()] if m else text


def extract_repos(head: str) -> list[dict[str, str | None]]:
    """Extract GitHub repos from header metadata (Repo/Repos/Active branch/tables), preserving order."""
    seen: dict[str, dict[str, str | None]] = {}
    for line in head.splitlines():
        # Skip non-repo citation links inside prose lines like "**Site:** ... blob/..."
        if line.startswith('**Site:**') or line.startswith('**Paper:**'):
            continue
        for m in GH_REPO_RE.finditer(line):
            owner, repo = m.group(1), m.group(2)
            # Strip trailing punctuation or .git
            repo = re.sub(r'\.git$', '', repo)
            key = f'{owner}/{repo}'
            low = key.lower()
            if low in seen:
                continue
            # Check for a pushed/commit date on the same line after this match
            tail = line[m.end():]
            dm = re.search(r'(?:pushed|last commit|commit|release)[^;|\n]*?(20\d{2}-\d{2}-\d{2})', tail, re.I)
            if not dm:
                # Table rows like `| [Kani](url) | 3,275 | 2026-08-03 |`
                dm = re.search(r'\|\s*(20\d{2}-\d{2}-\d{2})\s*\|', tail)
            seen[low] = {
                'repo': key,
                'url': f'https://github.com/{key}',
                'noted_date': dm.group(1) if dm else None,
            }
    return list(seen.values())


def extract_verified_date(head: str) -> str | None:
    """Extract explicit verification date, falling back to noted header dates."""
    # 1. Standardized **Verified:** YYYY-MM-DD
    m = re.search(r'^\*\*Verified:\*\*[^\n]*?\b(20\d{2}-\d{2}-\d{2})\b', head, re.M)
    if m:
        return m.group(1)
    # 2. Inline "verified ... YYYY-MM-DD" or "GitHub API ... YYYY-MM-DD" or "as of YYYY-MM-DD"
    for pat in (
        r'verified[^\n;)]*?\b(20\d{2}-\d{2}-\d{2})\b',
        r'GitHub API[^\n;)]*?\b(20\d{2}-\d{2}-\d{2})\b',
        r'as of\s+(20\d{2}-\d{2}-\d{2})\b',
    ):
        m = re.search(pat, head, re.I)
        if m:
            return m.group(1)
    # 3. Fallback: latest pushed / last commit / release date mentioned in header
    dates = []
    for m in re.finditer(r'(?:pushed|last commit|rolling release|last moved|squashed commit)[^\n;)]*?\b(20\d{2}-\d{2}-\d{2})\b', head, re.I):
        dates.append(m.group(1))
    if dates:
        return max(dates)
    all_dates = DATE_RE.findall(head)
    return max(all_dates) if all_dates else None


def extract_pinned_shas(text: str, head: str) -> list[dict[str, str | None]]:
    """Extract pinned commit SHAs from **Verified:**, **Clone inspected:**, and permalink URLs."""
    pins: dict[str, dict[str, str | None]] = {}
    # Permalinks in the whole document: github.com/owner/repo/(blob|tree|commit)/<sha>
    for m in PINNED_URL_RE.finditer(text):
        repo, sha = m.group(1), m.group(2)
        short = sha[:12]
        pins.setdefault(short, {'sha': sha, 'repo': repo, 'source': 'permalink'})
    # Explicit `commit <sha>` or `at `<sha>`` in header
    for pat in (
        r'\bcommit\s+`?([0-9a-f]{7,40})`?',
        r'\bat\s+`([0-9a-f]{7,40})`',
        r'\(([0-9a-f]{7,40})\)',
    ):
        for m in re.finditer(pat, head):
            sha = m.group(1)
            if not re.search(r'[a-f]', sha) and len(sha) < 10:
                continue
            short = sha[:12]
            if not any(k.startswith(short) or short.startswith(k) for k in pins):
                pins[short] = {'sha': sha, 'repo': None, 'source': 'header'}
    return list(pins.values())


def extract_scorecard_text(text: str) -> str:
    m = re.search(r'^## Scorecard[^\n]*\n(.*?)(?=^## |\Z)', text, re.M | re.S)
    return m.group(1) if m else ''


def parse_writeup(path: pathlib.Path, master_map: dict[str, str], score_flags: dict[str, dict[str, int]]) -> dict:
    text = path.read_text()
    head = header_text(text)
    project = master_map.get(path.name, path.stem)
    flags = score_flags.get(project, {'dagger_cells': 0, 'open_cells': 0, 'dagger_axes': 0, 'open_axes': 0, 'approach_daggers': 0})
    all_links = MD_LINK_RE.findall(text)
    sc_text = extract_scorecard_text(text)
    sc_links = MD_LINK_RE.findall(sc_text)
    # Also count links inside the Clauses column (from _SCORES.md Why) vs Note column
    verified_line = re.search(r'^\*\*Verified:\*\*\s*(.+)$', head, re.M)
    return {
        'slug': path.stem,
        'file': path.name,
        'project': project,
        'verified_date': extract_verified_date(head),
        'has_verified_field': bool(verified_line),
        'repos': extract_repos(head),
        'pinned_shas': extract_pinned_shas(text, head),
        'link_count': len(all_links),
        'unique_link_count': len(set(all_links)),
        'scorecard_link_count': len(sc_links),
        'dagger_cells': flags['dagger_cells'],
        'dagger_axes': flags['dagger_axes'],
        'open_cells': flags['open_cells'],
        'open_axes': flags['open_axes'],
        'approach_daggers': flags['approach_daggers'],
    }


def get_github_token() -> str | None:
    for var in ('GITHUB_TOKEN', 'GH_TOKEN'):
        val = os.environ.get(var, '').strip()
        if val:
            return val
    try:
        res = subprocess.run(['gh', 'auth', 'token'], capture_output=True, text=True, timeout=5)
        if res.returncode == 0 and res.stdout.strip():
            return res.stdout.strip()
    except (FileNotFoundError, subprocess.SubprocessError):
        pass
    return None


def gh_request(url: str, token: str | None) -> tuple[int, dict, dict[str, str]]:
    headers = {
        'Accept': 'application/vnd.github+json',
        'User-Agent': 'disp-survey-drift/1.0',
        'X-GitHub-Api-Version': '2022-11-28',
    }
    if token:
        headers['Authorization'] = f'Bearer {token}'
    req = urllib.request.Request(url, headers=headers)
    try:
        with urllib.request.urlopen(req, timeout=20) as resp:
            body = json.loads(resp.read().decode('utf-8'))
            hdrs = {k.lower(): v for k, v in resp.headers.items()}
            return resp.status, body, hdrs
    except urllib.error.HTTPError as e:
        try:
            body = json.loads(e.read().decode('utf-8'))
        except Exception:
            body = {'message': str(e)}
        return e.code, body, {k.lower(): v for k, v in e.headers.items()}
    except Exception as e:
        return 0, {'message': str(e)}, {}


def fetch_repo_state(repo: str, since_date: str | None, token: str | None) -> dict:
    base = f'https://api.github.com/repos/{repo}'
    status, info, _ = gh_request(base, token)
    if status != 200:
        return {
            'repo': repo,
            'error': f'HTTP {status}: {info.get("message", "unknown error")}',
        }
    default_branch = info.get('default_branch') or 'main'
    pushed_at = (info.get('pushed_at') or '')[:10]
    result: dict = {
        'repo': info.get('full_name', repo),
        'default_branch': default_branch,
        'pushed_at': pushed_at,
        'stars': info.get('stargazers_count'),
        'archived': bool(info.get('archived')),
        'head_sha': None,
        'head_date': None,
        'latest_release': None,
        'latest_release_date': None,
        'commits_since_verified': None,
    }

    # HEAD SHA on default branch
    c_status, c_info, _ = gh_request(f'{base}/commits/{urllib.parse.quote(default_branch, safe="")}', token)
    if c_status == 200 and isinstance(c_info, dict):
        result['head_sha'] = (c_info.get('sha') or '')[:12]
        result['head_sha_full'] = c_info.get('sha')
        c_date = (c_info.get('commit', {}).get('committer') or {}).get('date') or ''
        result['head_date'] = c_date[:10] if c_date else None

    # Latest release (fallback to latest tag)
    r_status, r_info, _ = gh_request(f'{base}/releases/latest', token)
    if r_status == 200 and isinstance(r_info, dict) and r_info.get('tag_name'):
        result['latest_release'] = r_info.get('tag_name')
        pub = r_info.get('published_at') or r_info.get('created_at') or ''
        result['latest_release_date'] = pub[:10] if pub else None
    else:
        t_status, t_info, _ = gh_request(f'{base}/tags?per_page=1', token)
        if t_status == 200 and isinstance(t_info, list) and t_info:
            result['latest_release'] = f"tag:{t_info[0].get('name')}"

    # Commits since verified date on default branch (exact via Link rel="last" with per_page=1)
    if since_date:
        q = urllib.parse.urlencode({
            'sha': default_branch,
            'since': f'{since_date}T23:59:59Z',
            'per_page': '1',
        })
        l_status, l_body, l_hdrs = gh_request(f'{base}/commits?{q}', token)
        if l_status == 200 and isinstance(l_body, list):
            link = l_hdrs.get('link', '')
            lm = re.search(r'[?&]page=(\d+)>;\s*rel="last"', link)
            if lm:
                result['commits_since_verified'] = int(lm.group(1))
            else:
                result['commits_since_verified'] = len(l_body)

    return result


def days_between(d1: str | None, d2: str | None) -> int | None:
    if not d1 or not d2:
        return None
    try:
        return (dt.date.fromisoformat(d2) - dt.date.fromisoformat(d1)).days
    except ValueError:
        return None


def print_offline_table(entries: list[dict]) -> None:
    print(f"{'Write-up':<30} {'Verified':<10} {'Repos':>5} {'Pins':>4} {'Links':>5} {'SC':>3} {'†':>3} {'?':>3}")
    print('-' * 72)
    for e in entries:
        ver = e['verified_date'] or 'missing'
        flag = '' if e['has_verified_field'] else '*'
        print(
            f"{e['slug']:<30} {ver:<10} {len(e['repos']):>5} {len(e['pinned_shas']):>4} "
            f"{e['link_count']:>5} {e['scorecard_link_count']:>3} "
            f"{e['dagger_cells']:>3} {e['open_cells']:>3} {flag}"
        )
    print('-' * 72)
    n = len(entries)
    with_links = sum(1 for e in entries if e['link_count'] > 0)
    with_sc = sum(1 for e in entries if e['scorecard_link_count'] > 0)
    with_pins = sum(1 for e in entries if e['pinned_shas'])
    with_ver = sum(1 for e in entries if e['has_verified_field'])
    tot_links = sum(e['link_count'] for e in entries)
    tot_sc = sum(e['scorecard_link_count'] for e in entries)
    tot_d = sum(e['dagger_cells'] for e in entries)
    tot_da = sum(e['dagger_axes'] for e in entries)
    tot_q = sum(e['open_cells'] for e in entries)
    tot_app = sum(e['approach_daggers'] for e in entries)
    print(
        f"Summary ({n} write-ups): {with_links}/{n} with inline links ({tot_links} total) · "
        f"{with_sc}/{n} with scorecard links ({tot_sc} total) · {with_pins}/{n} with pinned SHAs · "
        f"{with_ver}/{n} with **Verified:** field"
    )
    print(
        f"Scorecard flags (_SCORES.md): {tot_da} axis rows / {tot_d} clause cells with † "
        f"(+{tot_app} in Approach) · {tot_q} open (?) cells"
    )
    if with_ver < n:
        print('(* = date inferred from header prose rather than an explicit **Verified:** line)')


def print_online_table(rows: list[dict], limit: int | None) -> None:
    shown = rows[:limit] if limit else rows
    print(
        f"{'Write-up':<28} {'Repo':<38} {'Verified':<10} {'Pushed':<10} "
        f"{'ΔCom':>6} {'ΔDays':>5} {'HEAD':<13} {'Release / Tag'}"
    )
    print('-' * 132)
    for r in shown:
        if r.get('error'):
            print(f"{r['slug']:<28} {r['repo']:<38} {r['verified_date'] or '—':<10} ERROR: {r['error']}")
            continue
        rel = r['latest_release'] or '—'
        if r.get('latest_release_date'):
            rel = f"{rel} ({r['latest_release_date']})"
        dc = '—' if r['commits_since_verified'] is None else str(r['commits_since_verified'])
        dd = '—' if r['drift_days'] is None else f"{r['drift_days']:+d}"
        pin_mark = ''
        if r.get('pin_matches_head') is True:
            pin_mark = '='
        elif r.get('pin_matches_head') is False:
            pin_mark = '!'
        head_s = (r['head_sha'] or '—') + pin_mark
        print(
            f"{r['slug']:<28} {r['repo']:<38} {r['verified_date'] or '—':<10} {r['pushed_at'] or '—':<10} "
            f"{dc:>6} {dd:>5} {head_s:<13} {rel}"
        )
    print('-' * 132)
    ok = [r for r in rows if not r.get('error')]
    errs = [r for r in rows if r.get('error')]
    drifted = [r for r in ok if (r.get('commits_since_verified') or 0) > 0 or (r.get('drift_days') or 0) > 0]
    print(
        f"Checked {len(rows)} repos across {len({r['slug'] for r in rows})} write-ups: "
        f"{len(drifted)} drifted since verified date · {len(ok) - len(drifted)} current · {len(errs)} errors"
    )
    print('HEAD suffix: `=` matches pinned SHA in write-up · `!` pinned SHA differs from current HEAD')


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('slugs', nargs='*', help='optional write-up slugs (e.g. vine vx)')
    ap.add_argument('--offline', action='store_true', help='offline epistemic coverage audit only (no network)')
    ap.add_argument('--json', action='store_true', help='output structured JSON')
    ap.add_argument('--limit', type=int, default=None, help='limit rows printed in online table')
    args = ap.parse_args()

    master_map = load_master_map()
    score_flags = load_score_flags()
    paths = sorted(
        p for p in DIR.glob('*.md')
        if not p.name.startswith('_') and p.name not in EXCLUDED
    )
    if args.slugs:
        want = {s.removesuffix('.md') for s in args.slugs}
        paths = [p for p in paths if p.stem in want]
        if not paths:
            print(f'No matching write-ups for: {", ".join(args.slugs)}', file=sys.stderr)
            return 2

    entries = [parse_writeup(p, master_map, score_flags) for p in paths]

    if args.offline:
        if args.json:
            print(json.dumps({'mode': 'offline', 'writeups': entries}, indent=2))
        else:
            print_offline_table(entries)
        return 0

    token = get_github_token()
    if not token:
        print('Warning: no GITHUB_TOKEN or gh auth token found; unauthenticated rate limits apply.', file=sys.stderr)

    # Deduplicate (repo, since_date) queries
    tasks: list[tuple[dict, dict, str | None]] = []
    unique_queries: dict[tuple[str, str | None], dict] = {}
    for e in entries:
        for repo_info in e['repos']:
            since = e['verified_date'] or repo_info.get('noted_date')
            key = (repo_info['repo'], since)
            tasks.append((e, repo_info, since))
            unique_queries[key] = {}

    with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
        futs = {
            pool.submit(fetch_repo_state, repo, since, token): (repo, since)
            for (repo, since) in unique_queries
        }
        for fut in concurrent.futures.as_completed(futs):
            key = futs[fut]
            unique_queries[key] = fut.result()

    rows: list[dict] = []
    for e, repo_info, since in tasks:
        live = unique_queries[(repo_info['repo'], since)]
        pin_match: bool | None = None
        head_full = live.get('head_sha_full') or live.get('head_sha') or ''
        if head_full and e['pinned_shas']:
            repo_pins = [
                p['sha'] for p in e['pinned_shas']
                if p['repo'] is None or p['repo'].lower() == repo_info['repo'].lower()
            ]
            if repo_pins:
                pin_match = any(head_full.startswith(s) or s.startswith(head_full) for s in repo_pins)
        row = {
            'slug': e['slug'],
            'project': e['project'],
            'repo': live.get('repo', repo_info['repo']),
            'verified_date': since,
            'noted_date': repo_info.get('noted_date'),
            'pushed_at': live.get('pushed_at'),
            'head_sha': live.get('head_sha'),
            'head_date': live.get('head_date'),
            'default_branch': live.get('default_branch'),
            'stars': live.get('stars'),
            'archived': live.get('archived'),
            'latest_release': live.get('latest_release'),
            'latest_release_date': live.get('latest_release_date'),
            'commits_since_verified': live.get('commits_since_verified'),
            'drift_days': days_between(since, live.get('pushed_at')),
            'pin_matches_head': pin_match,
            'error': live.get('error'),
        }
        rows.append(row)

    # Rank by staleness: errors last; highest commits_since_verified first, then drift_days
    rows.sort(
        key=lambda r: (
            1 if r.get('error') else 0,
            -(r['commits_since_verified'] if r['commits_since_verified'] is not None else -1),
            -(r['drift_days'] if r['drift_days'] is not None else -99999),
            r['slug'],
        )
    )

    if args.json:
        print(json.dumps({'mode': 'online', 'checked_at': dt.date.today().isoformat(), 'repos': rows, 'writeups': entries}, indent=2))
    else:
        print_online_table(rows, args.limit)
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
