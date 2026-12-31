#!/usr/bin/env python3
"""Checks links/anchors, forbidden status wording and requirement coverage in docs."""
import os, re, sys, unicodedata

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DESIGN = os.path.join(ROOT, 'docs', 'design')

def rel(p):
    return os.path.relpath(p, ROOT)

def is_ignored(path):
    return '/archive/' in path.replace(os.sep, '/') or '/research/' in path.replace(os.sep, '/')

def iter_md():
    for base in (os.path.join(ROOT, 'README.md'), os.path.join(ROOT, 'docs', 'USAGE.md')):
        if os.path.exists(base):
            yield base
    for dirpath, dirnames, filenames in os.walk(DESIGN):
        dirnames[:] = [d for d in dirnames if d != 'archive']
        for fn in filenames:
            if fn.endswith('.md'):
                yield os.path.join(dirpath, fn)

def github_slug(text):
    # Strip markdown emphasis/code/link syntax roughly.
    t = re.sub(r'`([^`]*)`', r'\1', text)
    t = re.sub(r'\[([^\]]*)\]\([^)]*\)', r'\1', t)
    t = re.sub(r'<[^>]+>', '', t)
    t = t.strip().lower()
    out = []
    for ch in t:
        cat = unicodedata.category(ch)
        if ch.isalnum() or ch in '-_':
            out.append(ch)
        elif ch == ' ' or ch == ' ':
            out.append('-')
        # punctuation dropped
    return ''.join(out)

def anchors_for(path):
    anchors = set()
    with open(path, encoding='utf-8') as f:
        for line in f:
            m = re.match(r'<a\s+id="([^"]+)"', line.strip())
            if m:
                anchors.add(m.group(1))
            m = re.match(r'^(#{1,6})\s+(.*)$', line)
            if m:
                anchors.add(github_slug(m.group(2)))
    return anchors

all_md = list(iter_md())
link_re = re.compile(r'(?<!!)\[[^\]]*\]\(([^)\s]+)\)')
problems = []

for path in all_md:
    try:
        text = open(path, encoding='utf-8').read()
    except Exception as e:
        problems.append(f'read error {rel(path)}: {e}')
        continue
    in_code = False
    for line_no, line in enumerate(text.splitlines(), 1):
        if line.strip().startswith('```'):
            in_code = not in_code
            continue
        if in_code:
            continue
        for m in link_re.finditer(line):
            target = m.group(1)
            if target.startswith(('http://', 'https://', 'mailto:', '#')):
                if target.startswith('#'):
                    anchor = target[1:]
                    if anchor not in anchors_for(path):
                        problems.append(f'{rel(path)}:{line_no}: missing anchor #{anchor}')
                continue
            if target.startswith(('file://',)):
                continue
            if '#' in target:
                file_part, anchor = target.split('#', 1)
            else:
                file_part, anchor = target, ''
            if not file_part:
                continue
            dest = os.path.normpath(os.path.join(os.path.dirname(path), file_part))
            if not os.path.exists(dest):
                problems.append(f'{rel(path)}:{line_no}: missing link target {target}')
                continue
            if anchor and dest.endswith('.md'):
                if anchor not in anchors_for(dest):
                    problems.append(f'{rel(path)}:{line_no}: missing anchor {target}')

# Forbidden process/status wording in normative docs.
normative = [p for p in all_md if '/technical/' in p.replace(os.sep, '/') and '/research/' not in p.replace(os.sep, '/')
             or p.endswith(os.path.join('design', 'core.md'))
             or p.endswith(os.path.join('design', 'requirements.md'))
             or '/workflows/' in p.replace(os.sep, '/')]
bad_words = re.compile(r'待实现|待验证|原型已实现|建议实现|当前困难|早期候选|一致性提案|待讨论|候选实现|既有决定与早期候选|仍待确认|待确认（|提案')
for path in normative:
    text = open(path, encoding='utf-8').read()
    in_code = False
    for line_no, line in enumerate(text.splitlines(), 1):
        if line.strip().startswith('```'):
            in_code = not in_code
            continue
        if in_code:
            continue
        m = bad_words.search(line)
        if m:
            problems.append(f'{rel(path)}:{line_no}: forbidden wording "{m.group(0)}"')

# Decision references exist.
dec_text = open(os.path.join(DESIGN, 'decisions.md'), encoding='utf-8').read()
decision_ids = set(re.findall(r'^### D(\d+)', dec_text, re.M))
for path in all_md:
    if is_ignored(path) or path.endswith('decisions.md') or path.endswith('design/README.md'):
        continue
    text = open(path, encoding='utf-8').read()
    for line_no, line in enumerate(text.splitlines(), 1):
        for m in re.finditer(r'\bD(\d{2,3})\b', line):
            if m.group(1) not in decision_ids:
                problems.append(f'{rel(path)}:{line_no}: unknown decision D{m.group(1)}')

# Requirement coverage in status.md.
req_text = open(os.path.join(DESIGN, 'requirements.md'), encoding='utf-8').read()
status_text = open(os.path.join(DESIGN, 'status.md'), encoding='utf-8').read()
reqs = sorted(set(re.findall(r'\b((?:R-[A-Z]+-\d{2})|(?:NFR-\d{2}))\b', req_text)))
for r in reqs:
    if r not in status_text:
        problems.append(f'status.md: missing requirement row for {r}')

if problems:
    print(f'DOCS CHECK FAILED: {len(problems)} problem(s)')
    for p in problems:
        print(' -', p)
    sys.exit(1)
print(f'DOCS CHECK OK: {len(all_md)} markdown files, {len(reqs)} requirements covered')
