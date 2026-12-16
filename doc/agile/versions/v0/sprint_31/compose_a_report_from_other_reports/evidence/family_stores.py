"""Classify the ORE output catalogue's families by the result store post-processing routes them to."""
import re, sys
root = sys.argv[1]
t = open(root + '/projects/ores.ore/core/src/results/output_catalogue_data.cpp').read()
text = set(re.findall(r'\{"([a-z_]+)",', open(root + '/projects/ores.ore/core/src/results/text_value_reader.cpp').read()))
cat = open(root + '/projects/ores.ore/core/src/results/output_catalogue.cpp').read()
mkt = set(re.findall(r'"([a-z_]+)"', cat[cat.index('bool is_market_state'):cat.index('const std::vector<output_family>& output_families')]))
groups = {}
for l in (l for l in t.split('\n') if l.count('\t') == 13):
    f = l.split('\t'); code = f[0]; keys = f[4].split(',')
    g = ('market state' if code in mkt else 'cashflows' if 'CashflowNo' in keys and 'LegNo' in keys
         else 'text values' if code in text else 'metrics')
    groups.setdefault(g, []).append(code)
for g in sorted(groups):
    print(f"{g}\t{len(groups[g])}\t{', '.join(groups[g])}")
