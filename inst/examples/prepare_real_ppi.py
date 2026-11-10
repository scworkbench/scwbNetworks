#!/usr/bin/env python3
"""Audit the pinned example offline: DATA_DIRECTORY OUTPUT_DIRECTORY. No API."""
import csv,gzip,json,re,sys
from pathlib import Path
source,out=map(Path,sys.argv[1:3]);out.mkdir(parents=True,exist_ok=False)
design=json.loads((source/'design.json').read_text())
with (source/'uniprot-query.tsv').open() as stream:mapping_rows=list(csv.DictReader(stream,delimiter='\t'))
mapping={}
for row in mapping_rows:
 symbol=row['Gene Names (primary)']
 if symbol in design['panel_symbols']:
  assert symbol not in mapping,'Ambiguous reviewed primary-symbol mapping'
  mapping[symbol]=row
assert set(mapping)==set(design['panel_symbols'])
nodes=[dict(node_id=mapping[s]['Entry'],symbol=s,protein_name=mapping[s]['Protein names'],taxid=9606,selected_mrn=s in design['selected_symbols']) for s in design['panel_symbols']]
ids={n['node_id'] for n in nodes};edges=[];audit=[]
with gzip.open(source/'intact.mitab.gz','rt') as stream:
 for line,row in enumerate(csv.reader(stream,delimiter='\t',quoting=csv.QUOTE_NONE),1):
  assert len(row)==42,'Expected documented MITAB2.7 columns'
  a,b=(v.removeprefix('uniprotkb:') for v in row[:2]);reason='included'
  if not all(re.search(r'taxid:9606(?:\(|$)',row[i]) for i in [9,10]):reason='not_both_human'
  elif not all('MI:0326' in row[i] for i in [20,21]):reason='not_both_protein'
  elif row[35]!='false':reason='negative_or_unspecified'
  elif a not in ids or b not in ids:reason='outside_exact_primary_accessions'
  elif not re.search(r'MI:(0915|0407)',row[11]):reason='interaction_type_outside_explicit_physical_whitelist'
  audit.append(dict(evidence_row=line,status=reason,interaction_id=row[13]))
  if reason!='included':continue
  edges.append(dict(edge_id=f'intact.row.{line:06d}',source=a,target=b,evidence_row=line,intact_id=row[13],pubmed_ids='|'.join(re.findall(r'pubmed:(\d+)',row[8])),interaction_type=row[11],detection_method=row[6],complex_expansion=row[15],spoke_expanded='MI:1060' in row[15],direct_interaction='MI:0407' in row[11],source_database=row[12]))
for name,rows in [('nodes.tsv',nodes),('edges.tsv',edges),('filter_audit.tsv',audit)]:
 with (out/name).open('w',newline='') as stream:
  writer=csv.DictWriter(stream,fieldnames=list(rows[0]),delimiter='\t',lineterminator='\n');writer.writeheader();writer.writerows(rows)
print(f'{len(nodes)} panel proteins; {len(edges)} retained source rows; {len(audit)} raw records accounted for')
