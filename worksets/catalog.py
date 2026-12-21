"""Index the frozen 2023 catalogue with the filters from _targets.R."""
import gzip
import os
import re
import sys
from collections import Counter

def period(fields):
    if len(fields) < 19 or fields[18].strip() != b'eng':
        return None
    year = fields[16].strip()
    if not year.isdigit() or not 1700 <= int(year) <= 2019:
        return None
    first = re.search(rb'[0-9]{4}', fields[12])
    if first and int(first.group()) <= int(year):
        return int(year) // 10 * 10
    return None

if __name__ == '__main__':
    handles = {y:open('state/%d.ids.part'%y,'wb') for y in range(1700,2020,10)}
    sizes = Counter()
    for line in sys.stdin.buffer:
        data = line.split(b'\t',19)
        y = period(data)
        if y:
            handles[y].write(data[0]+b'\n')
            sizes[y] += 1
    for y, out in handles.items():
        out.close()
        if sizes[y] == 0:
            raise ValueError('Empty catalogue slice %d'%y)
        os.replace(out.name,out.name[:-5])
    print('Eligible',sum(sizes.values()),sorted(sizes.items()))
