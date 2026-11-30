import csv, random, json, os, sys, collections
root = sys.argv[1]; out = sys.argv[2]
R = lambda p: list(csv.DictReader(open(os.path.join(root, p), encoding='utf-8')))
spec = R('config/report_tables.csv')
disp = {'ti': set(), 'publications': set()}
for r in spec:
    for c in r['criterion_id'].split(';'): disp[r['topic']].add(c.strip())
pool = []
for topic, f in [('ti', 'data/ti_assessments.csv'), ('publications', 'data/publications_assessments.csv')]:
    for r in R(f):
        if r['criterion_id'] in disp[topic]:
            pool.append(dict(topic=topic, solution_id=r['solution_id'], solution=r['solution'], criterion_id=r['criterion_id'], assessment=r['assessment']))
rng = random.Random(20261012)
strata = collections.defaultdict(list)
for p in pool: strata[(p['topic'], p['assessment'])].append(p)
N = {'ti': 20, 'publications': 20}
sample = []
for topic in N:
    keys = [k for k in strata if k[0] == topic]
    tot = sum(len(strata[k]) for k in keys)
    alloc = {k: max(2, round(N[topic] * len(strata[k]) / tot)) for k in keys}
    while sum(alloc.values()) > N[topic]:
        kmax = max(alloc, key=lambda k: alloc[k]); alloc[kmax] -= 1
    while sum(alloc.values()) < N[topic]:
        kmax = max(keys, key=lambda k: len(strata[k]) - alloc[k]); alloc[kmax] += 1
    for k in sorted(keys):
        sample += rng.sample(sorted(strata[k], key=lambda p: (p['solution_id'], p['criterion_id'])), alloc[k])
ti_part = [x for x in sample if x['topic'] == 'ti']; pub_part = [x for x in sample if x['topic'] != 'ti']
rng.shuffle(ti_part); rng.shuffle(pub_part); sample = ti_part + pub_part
for i, s in enumerate(sample, 1): s['item_id'] = f'B{i:02d}'
with open(out, 'w', encoding='utf-8', newline='') as f:
    w = csv.DictWriter(f, fieldnames=['item_id', 'topic', 'solution_id', 'solution', 'criterion_id', 'assessment'], lineterminator='\n')
    w.writeheader(); w.writerows(sample)
print(len(pool), {k: len(v) for k, v in strata.items()})
print(collections.Counter((s['topic'], s['assessment']) for s in sample))
