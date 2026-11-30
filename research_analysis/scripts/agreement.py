import csv, json, sys, collections
key = {r['item_id']: r for r in csv.DictReader(open(sys.argv[1], encoding='utf-8'))}
ans = {}
for f in sys.argv[2:]:
    for a in json.load(open(f, encoding='utf-8')): ans[a['item_id']] = a
cats = ['Да', 'Нет', 'Не установлено']
def kappa(pairs):
    n = len(pairs); po = sum(a == b for a, b in pairs) / n
    ca = collections.Counter(a for a, _ in pairs); cb = collections.Counter(b for _, b in pairs)
    pe = sum(ca[c] * cb[c] for c in cats) / n / n
    return po, (po - pe) / (1 - pe) if pe < 1 else 1.0
for label, sel in [('Все', lambda t: True), ('TI', lambda t: t == 'ti'), ('Публикации', lambda t: t == 'publications')]:
    pairs = [(key[i]['assessment'], ans[i]['assessment']) for i in sorted(key) if sel(key[i]['topic'])]
    po, k = kappa(pairs)
    print(f'{label}: n={len(pairs)} совпадение={po:.0%} kappa={k:.2f}')
m = collections.Counter((key[i]['assessment'], ans[i]['assessment']) for i in key)
print('матрица (исходная -> независимая):'); [print(' ', k, v) for k, v in sorted(m.items())]
print('\nРасхождения:')
for i in sorted(key):
    if key[i]['assessment'] != ans[i]['assessment']:
        a = ans[i]
        print(f"{i} {key[i]['solution_id']} {key[i]['solution'][:24]} {key[i]['criterion_id']}: исх={key[i]['assessment']} незав={a['assessment']} ({a.get('confidence')}) | {a.get('quote','')[:150]} | {a.get('note','')[:150]}")
