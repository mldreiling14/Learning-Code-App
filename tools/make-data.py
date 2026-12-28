"""Builds www/js/data.js: the made-up health-clinic tables used in every level. Run: python3 tools/make-data.py"""
import json, random, datetime as dt
random.seed(611)
counties = ['Alder', 'Bristow', 'Cedar Fork', 'Dunmore', 'Eastlake', 'Fenwick', 'Garnet', 'Hollis']
names = 'Riverside,Oak Street,Hilltop,Mill Creek,Lakeview,Northgate,Harbor,Pine Ridge,Meadow,Union,Stonebridge,Westend,Maple,Summit,Foundry,Crossroads,Orchard,Bayside,Prairie,Lantern,Juniper,Canal,Ferry Road,Quarry'.split(',')
opened = set()
while len(opened) < 24: opened.add(dt.date(1994, 1, 1) + dt.timedelta(random.randrange(11000)))
opened = list(opened); random.shuffle(opened)
clinics = [[f'C{i+1:02}', n + ' Clinic', counties[i % 8], random.choice(['Rural', 'Rural', 'Urban']), opened[i].isoformat()] for i, n in enumerate(names)]
staffing = [[c[0]] + [max(2, round(random.gauss(14, 5))) for _ in range(4)] for c in clinics]
services = ['primary', 'dental', 'pharmacy', 'counseling']; base = [38, 52, 16, 44]
no_visits = {'C17', 'C23'}
active = [c[0] for c in clinics if c[0] not in no_visits]
w = [random.uniform(.4, 1.8) for _ in active]
visits = []
for i in range(1200):
    s = random.choices(range(4), [45, 20, 25, 10])[0]
    wait = max(2, round(random.lognormvariate(0, .45) * base[s]))
    sat = min(5, max(1, round(random.gauss(4.6 - wait * .022, .8))))
    month = random.choices(range(12), [9, 8, 9, 10, 10, 9, 7, 8, 10, 11, 9, 7])[0]
    d = dt.date(2025, month + 1, random.randrange(1, 29))
    cid = random.choices(active, w)[0] if random.random() > .012 else random.choice(['C31', 'C99'])
    visits.append([f'V{i+1:04}', cid, d.isoformat(), services[s], None if random.random() < .07 else wait,
                   None if random.random() < .12 else sat, random.choice([random.randrange(1, 18), random.randrange(18, 65), random.randrange(18, 65), random.randrange(65, 93)])])
def mess(r):
    r = r[:]
    if random.random() < .35: y, m, d = r[2].split('-'); r[2] = f'{m}/{d}/{y}'
    r[3] = random.choice([str, str, str.title, str.upper, lambda s: ' ' + s, lambda s: s.title() + ' '])(r[3])
    r[4] = random.choice(['', 'n/a']) if r[4] is None else str(r[4])
    return r
raw = [mess(r) for r in visits]
for r in random.sample(raw, 45): raw.insert(random.randrange(len(raw)), r[:])
def table(cols, rows): return {'cols': [c.split(':')[0] for c in cols], 'types': [c.split(':')[1] for c in cols], 'rows': rows}
vc = ['visit_id:text', 'clinic_id:text', 'visit_date:text', 'service:text', 'wait_min:num', 'satisfaction:num', 'age:num']
data = {
  'clinics': table(['clinic_id:text', 'clinic_name:text', 'county:text', 'type:text', 'opened:text'], clinics),
  'visits_raw': table([c.replace('wait_min:num', 'wait_min:text') for c in vc], raw),
  'visits': table(vc, visits),
  'staffing': table(['clinic_id:text', 'q1:num', 'q2:num', 'q3:num', 'q4:num'], staffing),
}
open('www/js/data.js', 'w').write('// Made by tools/make-data.py. All clinics, counties and visits are invented.\nexport const DATA = ' + json.dumps(data, separators=(',', ':')) + ';\n')
from collections import Counter
print(sorted(Counter(v[1] for v in visits).values()), len(raw))
