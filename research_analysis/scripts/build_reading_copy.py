#!/usr/bin/env python3
"""Build a reading copy when R/Quarto are unavailable; uses stdlib and Pandoc.

The R implementation remains in R/analysis.R. This fallback validates the same
CSV inputs, renders tables and references, and records its own actual runtime.
Run from the project root: python3 scripts/build_reading_copy.py
"""
from collections import Counter
from html.parser import HTMLParser
from pathlib import Path
import csv
import hashlib
import json
import platform
import re
import subprocess

ROOT = Path(__file__).resolve().parents[1]
OUTPUT = ROOT / 'output'
PATTERN = r'\[\[((?:ti|pub):[A-Za-z0-9]+(?:; *(?:ti|pub):[A-Za-z0-9]+)*)\]\]'
VALID_FLAGS = {'Да', 'Нет', 'Не установлено'}


def read(name):
    with (ROOT / name).open(encoding='utf-8-sig', newline='') as f:
        return list(csv.DictReader(f))


def write_csv(name, fields, rows):
    with (OUTPUT / name).open('w', encoding='utf-8', newline='') as f:
        writer = csv.DictWriter(f, fieldnames=fields, quoting=csv.QUOTE_ALL, lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


def split_ids(value):
    return [item.strip() for item in value.split(';')]


def key(row):
    return row['solution_id'], row['criterion_id']


def normalize(value):
    return value.replace('pub:', 'publications:', 1)


def load(topic):
    return {name: read(f'data/{topic}_{name}.csv') for name in ['assessments', 'criteria', 'sources', 'solutions']}


def validate(corpus):
    rows = corpus['assessments']
    pairs = [key(r) for r in rows]
    expected = {(s['solution_id'], c['criterion_id']) for s in corpus['solutions'] for c in corpus['criteria']}
    assert len(set(pairs)) == len(pairs) and set(pairs) == expected, 'Incomplete or duplicate matrix'
    names = {s['solution_id']: s['solution'] for s in corpus['solutions']}
    sources = {s['source_id'] for s in corpus['sources']}
    snapshot = next(r['value'] for r in read('config/research_dates.csv') if r['field'] == 'dataset_snapshot')
    for r in rows:
        assert r['assessment'] in VALID_FLAGS
        assert r['solution'] == names[r['solution_id']]
        assert all(r.get(c, '').strip() for c in ['source_ids', 'evidence', 'scope', 'review_date', 'data_date', 'data_date_basis'])
        assert all(s and s in sources for s in split_ids(r['source_ids']))
        assert re.fullmatch(r'\d{4}-\d{2}-\d{2}', r['data_date'])
        assert r['data_date_basis'] in {'individual_review', 'dataset_snapshot'}
        if r['data_date_basis'] == 'individual_review':
            assert r['review_date'] == r['data_date']
        else:
            assert r['review_date'] == 'НД' and r['data_date'] == snapshot


def markdown_table(fields, rows):
    def line(values):
        clean = [re.sub(r'[\r\n]+', ' ', str(v).replace('|', '&#124;')) for v in values]
        return '| ' + ' | '.join(clean) + ' |'
    return '\n'.join([line(fields), line(['---'] * len(fields))] + [line(r[f] for f in fields) for r in rows])


def main():
    OUTPUT.mkdir(exist_ok=True)
    corpora = {'ti': load('ti'), 'publications': load('publications')}
    for corpus in corpora.values():
        validate(corpus)
    pub = corpora['publications']
    detailed = dict(pub)
    detailed['assessments'] = read('data/publications_detailed_assessments.csv')
    detailed['criteria'] = read('data/publications_detailed_criteria.csv') + [r for r in pub['criteria'] if r['criterion_id'] in {'G05', 'G06', 'G07', 'G09'}]
    validate(detailed)
    mapping = {r['main_id']: r['source_id'] for r in read('config/publication_mapping.csv')}
    assert set(mapping) == {r['criterion_id'] for r in pub['criteria']}
    detail_index = {key(r): r for r in detailed['assessments']}
    for r in pub['assessments']:
        d = dict(detail_index[(r['solution_id'], mapping[r['criterion_id']])])
        d['criterion_id'] = r['criterion_id']
        assert d == r, ('Detailed/main mismatch', key(r))

    quality = read('data/evidence_quality.csv')
    quality_index = {(r['topic'], *key(r)): r for r in quality}
    assert len(quality_index) == len(quality) == 300
    for topic, corpus in corpora.items():
        for a in corpus['assessments']:
            q = quality_index[(topic, *key(a))]
            assert q['assessment'] == a['assessment']
            assert q['evidence_level'] in {'direct', 'indirect', 'insufficient', 'not_classified'}
            assert q['review_status'] in {'checked_document', 'saved_record_only'}
            assert q['classification_basis'].strip()
            assert set(split_ids(q['source_ids'])) <= {s['source_id'] for s in corpus['sources']}
            if q['review_status'] == 'checked_document':
                assert re.fullmatch(r'\d{4}-\d{2}-\d{2}', q['checked_at'])
                assert q['checked_url'].startswith(('http://', 'https://')) and q['locator']
            else:
                assert q['evidence_level'] not in {'direct', 'indirect'} and not q['checked_at']

    claims = read('config/report_claims.csv')
    for claim in claims:
        x = corpora[claim['topic']]
        ids = split_ids(claim['criterion_ids'])
        kind = claim['kind']
        if kind == 'solutions':
            count = len(x['solutions'])
        elif kind == 'criteria':
            count = len(x['criteria'])
        elif kind == 'assessments':
            count = len(x['assessments'])
        elif kind == 'yes':
            count = sum(r['criterion_id'] in ids and r['assessment'] == 'Да' for r in x['assessments'])
        elif kind == 'joint_yes':
            index = {key(r): r['assessment'] for r in x['assessments']}
            count = sum(all(index[(s['solution_id'], i)] == 'Да' for i in ids) for s in x['solutions'])
        else:
            raise ValueError('Unknown claim kind')
        assert count == int(claim['expected']), (claim['claim_id'], count, claim['expected'])

    spec = read('config/report_tables.csv')
    table_ids = list(dict.fromkeys(r['table_id'] for r in spec))
    scientific_ids = [i for r in spec if r['topic'] == 'publications' for i in split_ids(r['criterion_id'])]
    assert len(scientific_ids) == len(set(scientific_ids)) == len(pub['criteria'])
    assert set(scientific_ids) == {r['criterion_id'] for r in pub['criteria']}
    narrative = (ROOT / 'reports/research_narrative.md').read_text(encoding='utf-8')
    references = {r['topic'] + ':' + r['source_id']: r for r in read('data/references.csv')}

    def table_spec(table_id):
        return sorted([r for r in spec if r['table_id'] == table_id], key=lambda r: int(r['position']))

    def row_sources(topic, ids):
        x = corpora[topic]
        result = []
        for s in x['solutions']:
            used = {i for r in x['assessments'] if r['solution_id'] == s['solution_id'] and r['criterion_id'] in ids for i in split_ids(r['source_ids'])}
            result.append([r['source_id'] for r in x['sources'] if r['source_id'] in used])
        return result

    ordered_keys = []
    for event in re.finditer(PATTERN + r'|<!-- TABLE:([a-z_]+) -->', narrative):
        if event.group(1):
            ordered_keys.extend(normalize(k) for k in split_ids(event.group(1)))
        else:
            rows = table_spec(event.group(2))
            assert rows
            topic = rows[0]['topic']
            ids = {i for r in rows for i in split_ids(r['criterion_id'])}
            ordered_keys.extend(topic + ':' + k for ks in row_sources(topic, ids) for k in ks)
    for topic, x in corpora.items():
        used = {i for r in x['assessments'] for i in split_ids(r['source_ids'])}
        ordered_keys.extend(topic + ':' + r['source_id'] for r in x['sources'] if r['source_id'] in used)
    ordered_keys = list(dict.fromkeys(ordered_keys))
    assert set(ordered_keys) <= set(references)
    numbers = {k: n for n, k in enumerate(ordered_keys, 1)}

    def cite(keys):
        ns = sorted({numbers[normalize(k)] for k in keys})
        assert ns
        runs = [[ns[0]]]
        for n in ns[1:]:
            if n == runs[-1][-1] + 1:
                runs[-1].append(n)
            else:
                runs.append([n])
        def link(n):
            return f'[{n}](#ref-{n})'
        parts = [link(r[0]) + '–' + link(r[-1]) if len(r) >= 3 else ', '.join(link(i) for i in r) for r in runs]
        return '[' + ', '.join(parts) + ']'

    shorts = {(r['topic'], r['criterion_id']): r['short'] for r in read('config/short_labels.csv')}
    for table_id in table_ids:
        rows = table_spec(table_id)
        topic = rows[0]['topic']
        x = corpora[topic]
        index = {key(r): r['assessment'] for r in x['assessments']}
        all_ids = {i for r in rows for i in split_ids(r['criterion_id'])}
        sources = row_sources(topic, all_ids)
        fields = ['Решение'] + [r['label'] for r in rows] + ['Источники']
        table = []
        for pos, s in enumerate(x['solutions']):
            out = {'Решение': s['solution']}
            for r in rows:
                ids = split_ids(r['criterion_id'])
                flags = [index[(s['solution_id'], i)] for i in ids]
                if len(ids) == 1:
                    value = 'НУ' if flags[0] == 'Не установлено' else flags[0]
                else:
                    selected = [shorts[(topic, i)] for i, f in zip(ids, flags) if f == 'Да']
                    value = ', '.join(selected) if selected else 'Нет' if set(flags) == {'Нет'} else 'НУ'
                out[r['label']] = value
            out['Источники'] = cite(topic + ':' + i for i in sources[pos])
            table.append(out)
        marker = f'<!-- TABLE:{table_id} -->'
        assert narrative.count(marker) == 1
        narrative = narrative.replace(marker, '::: {.table-wrap}\n\n' + markdown_table(fields, table) + '\n\n:::')
        export = [{**r, 'Источники': re.sub(r'\[(\d+)\]\(#ref-\d+\)', r'\1', r['Источники'])} for r in table]
        write_csv(table_id + '.csv', fields, export)

    narrative = re.sub(PATTERN, lambda m: cite(split_ids(m.group(1))), narrative)
    appendix = []
    for topic, x in corpora.items():
        title = 'Источники сведений об угрозах' if topic == 'ti' else 'Инструменты работы с публикациями'
        index = {key(r): r for r in x['assessments']}
        table = []
        for s in x['solutions']:
            groups = []
            for c in x['criteria']:
                a = index[(s['solution_id'], c['criterion_id'])]
                group_key = a['assessment'], tuple(sorted(split_ids(a['source_ids'])))
                if groups and groups[-1]['key'] == group_key:
                    groups[-1]['names'].append(c['criterion'])
                else:
                    groups.append({'key': group_key, 'names': [c['criterion']], 'row': a})
            for pos, group in enumerate(groups):
                a = group['row']
                table.append({'Решение': s['solution'] if pos == 0 else '', 'Признаки': '; '.join(group['names']), 'Оценка': a['assessment'], 'Источники': cite(topic + ':' + i for i in split_ids(a['source_ids']))})
        appendix.append('### ' + title + '\n\n::: {.table-wrap .evidence}\n\n' + markdown_table(['Решение', 'Признаки', 'Оценка', 'Источники'], table) + '\n\n:::')
    narrative = narrative.replace('<!-- APPENDIX:evidence -->', '\n\n'.join(appendix))
    bibliography = '\n\n'.join(f'<span id="ref-{numbers[k]}">[{numbers[k]}]</span> {references[k]["citation"]}' for k in ordered_keys)
    narrative = narrative.replace('<!-- REFERENCES -->', bibliography)
    quality_counts = Counter(r['evidence_level'] for r in quality)
    labels = [('direct', 'Прямое основание'), ('indirect', 'Косвенное основание'), ('insufficient', 'Недостаточно сведений'), ('not_classified', 'Не классифицировано')]
    summary = [{'Уровень основания': label, 'Количество оценок': quality_counts[level]} for level, label in labels]
    narrative = narrative.replace('<!-- EVIDENCE_QUALITY_SUMMARY -->', '::: {.table-wrap .evidence-quality}\n\n' + markdown_table(['Уровень основания', 'Количество оценок'], summary) + '\n\n:::')
    assert not re.search(r'<!-- (?:TABLE:|APPENDIX:|REFERENCES|EVIDENCE_QUALITY)|\[\[(?:pub|ti):', narrative)
    (OUTPUT / 'research_report.md').write_text(narrative.rstrip() + '\n', encoding='utf-8')

    for topic, x in corpora.items():
        index = {key(r): r['assessment'] for r in x['assessments']}
        fields = ['Решение'] + [c['criterion'] for c in x['criteria']]
        table = [{'Решение': s['solution'], **{c['criterion']: index[(s['solution_id'], c['criterion_id'])] for c in x['criteria']}} for s in x['solutions']]
        write_csv(topic + '_comparison.csv', fields, table)
        summary = [{'Критерий': c['criterion'], **{flag: sum(r['criterion_id'] == c['criterion_id'] and r['assessment'] == flag for r in x['assessments']) for flag in ['Да', 'Нет', 'Не установлено']}} for c in x['criteria']]
        write_csv(topic + '_criterion_summary.csv', ['Критерий', 'Да', 'Нет', 'Не установлено'], summary)
    write_csv('references.csv', ['n', 'topic', 'source_id', 'citation'], [{'n': numbers[k], **references[k]} for k in ordered_keys])

    pandoc_version = subprocess.check_output(['pandoc', '--version'], text=True).splitlines()[0]
    subprocess.run(['pandoc', str(OUTPUT / 'research_report.md'), '--from=markdown+fenced_divs', '--to=html5', '--standalone', '--embed-resources', '--toc', '--toc-depth=3', '--metadata=lang:ru', '--metadata=pagetitle:Научные публикации как источник обогащения киберразведки', '--metadata=toc-title:Содержание', '--css=' + str(ROOT / 'reports/report.css'), '--output=' + str(OUTPUT / 'research_report.html')], check=True)

    class InspectHTML(HTMLParser):
        def __init__(self):
            super().__init__()
            self.ids, self.links, self.tables = [], [], 0
        def handle_starttag(self, tag, attrs):
            attrs = dict(attrs)
            if 'id' in attrs:
                self.ids.append(attrs['id'])
            if tag == 'a' and attrs.get('href', '').startswith('#'):
                self.links.append(attrs['href'][1:])
            self.tables += tag == 'table'
    inspector = InspectHTML()
    html = (OUTPUT / 'research_report.html').read_text(encoding='utf-8')
    inspector.feed(html)
    assert len(inspector.ids) == len(set(inspector.ids)), 'Duplicate HTML id'
    assert set(inspector.links) <= set(inspector.ids), 'Broken internal link'
    assert inspector.tables == 11, inspector.tables
    assert {f'ref-{n}' for n in numbers.values()} <= set(inspector.ids)
    assert '<link' not in html, 'HTML must embed styles'

    verification = {
        'release_date': '2026-10-12', 'revision': 'merge-6',
        'method': 'Проверка CSV и сборка читаемой копии выполнены Python и Pandoc; запуск R, testthat и Quarto в этой редакции не выполнялся.',
        'corpora': [{'topic': t, 'solutions': len(x['solutions']), 'criteria': len(x['criteria']), 'assessments': len(x['assessments']), 'sources': len(x['sources']), 'missing_pairs': 0, 'duplicates': 0} for t, x in corpora.items()],
        'detailed_records': len(detailed['assessments']), 'detailed_mapping_records_checked': len(pub['assessments']),
        'assessment_flags_changed_in_editorial_revisions': 1,
        'assessment_flags_changed_in_current_revision': 2,
        'focused_document_checks_retained_from_previous_release': sum(r['review_status'] == 'checked_document' for r in quality),
        'new_external_document_checks': sum(r['review_status'] == 'checked_document' and r['checked_at'] == '2026-10-12' for r in quality),
        'independent_review': json.loads((ROOT / 'provenance/independent_review/summary.json').read_text(encoding='utf-8'))['agreement'],
        'evidence_quality_counts': dict(quality_counts),
        'numeric_claims_checked': len(claims), 'broken_internal_links': 0,
        'R_executed': False, 'Quarto_executed': False, 'testthat_passed': None,
        'HTML_builder': pandoc_version, 'Python_version': platform.python_version(),
        'python_validation_passed': True, 'bibliography_entries': len(numbers),
        'report_tables': table_ids, 'HTML_tables': inspector.tables,
        'appendix_covers_all_criteria': True,
        'previous_release_verification': 'provenance/verification_before_editorial_20261011.json',
        'current_editorial_notes': 'provenance/merge_revision_20261012.json',
        'data_sha256': {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in sorted((ROOT / 'data').glob('*.csv'))}
    }
    (ROOT / 'provenance/verification.json').write_text(json.dumps(verification, ensure_ascii=False, indent=2) + '\n', encoding='utf-8')
    (ROOT / 'provenance/report_reference_map.json').write_text(json.dumps({str(numbers[k]): k for k in ordered_keys}, ensure_ascii=False, indent=2) + '\n', encoding='utf-8')
    print(json.dumps({k: verification[k] for k in ['revision', 'numeric_claims_checked', 'bibliography_entries', 'evidence_quality_counts', 'broken_internal_links', 'HTML_tables', 'python_validation_passed']}, ensure_ascii=False))


if __name__ == '__main__':
    main()
