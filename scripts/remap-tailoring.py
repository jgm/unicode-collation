#!/usr/bin/env python3
"""Remap the weights in a tailoring file from one DUCET version to another.

Usage: remap-tailoring.py OLD_ALLKEYS NEW_ALLKEYS INFILE OUTFILE

The tailorings in data/tailorings are extracted from the Perl module
Unicode::Collate, whose weights are relative to DUCET 13.0.0.  This
script translates them into the weight space of a newer allkeys.txt.

Each old weight that is assigned to a character in both tables is
mapped to that character's new weight.  Tailorings also use weights in
the gaps that DUCET leaves after base letters; these are mapped to the
same offset after the new weight of the preceding assigned weight.
Primaries >= 0x8000 (CJK overrides and implicit weights), primaries
below 0x0201, secondaries below 0x0020, and all tertiary and quaternary
weights are left unchanged.
"""
import bisect
import re
import sys

CE = re.compile(r'\[([.*])([0-9A-F]{4})\.([0-9A-F]{4})\.([0-9A-F]{4})'
                r'((?:\.[0-9A-F]{4})?)\]')


def parse(fn):
    out = []
    for ln in open(fn, encoding='utf-8'):
        body = ln.split('#')[0].strip()
        if not body or body.startswith('@'):
            out.append((ln, None, None))
            continue
        cps, ces = body.split(';', 1)
        out.append((ln, tuple(int(x, 16) for x in cps.split()),
                    [(m[0], int(m[1], 16), int(m[2], 16), int(m[3], 16), m[4])
                     for m in CE.findall(ces)]))
    return out


def load(fn):
    return {k: v for _, k, v in parse(fn) if k}


def weight_map(old, new, idx):
    """Map old weights at level idx to new ones, by aligning the
    entries for each key.  Single-CE entries take precedence over
    expansions, since an expansion's structure may change between
    versions."""
    aligned, single = {}, {}
    for k, ces in old.items():
        n = new.get(k)
        if n and len(n) == len(ces):
            for a, b in zip(ces, n):
                if a[idx] != 0:
                    aligned.setdefault(a[idx], set()).add(b[idx])
                    if len(ces) == 1:
                        single.setdefault(a[idx], set()).add(b[idx])
    aligned.update(single)
    result = {}
    for w, s in aligned.items():
        if len(s) > 1:
            print("ambiguous weight %04X -> %s" %
                  (w, ', '.join('%04X' % x for x in sorted(s))),
                  file=sys.stderr)
        result[w] = min(s)
    return result


def mapper(m, lo):
    keys = sorted(m)

    def go(w):
        if w < lo or w in m:
            return m.get(w, w)
        i = bisect.bisect_left(keys, w) - 1
        prev = keys[i]
        nw = m[prev] + (w - prev)
        if i + 1 < len(keys) and nw >= m[keys[i + 1]]:
            raise ValueError("no room for weight %04X after %04X" % (w, prev))
        return nw
    return go


def main(old_allkeys, new_allkeys, infile, outfile):
    old, new = load(old_allkeys), load(new_allkeys)
    primary = mapper(weight_map(old, new, 1), 0x0201)
    secondary = mapper(weight_map(old, new, 2), 0x0020)

    def remap(ce):
        v, p, s, t, q = ce
        if p >= 0x8000:
            return ce
        return (v, primary(p), secondary(s) if s else 0, t, q)

    lines = []
    for ln, k, ces in parse(infile):
        if k is None:
            lines.append(ln)
            continue
        cps = ln.split(';', 1)[0]
        comment = ln[ln.index('#'):] if '#' in ln else '\n'
        weights = ''.join('[%s%04X.%04X.%04X%s]' % remap(ce) for ce in ces)
        lines.append('%s; %s %s' % (cps, weights, comment))
    with open(outfile, 'w', encoding='utf-8') as f:
        f.write(''.join(lines))


if __name__ == '__main__':
    main(*sys.argv[1:])
