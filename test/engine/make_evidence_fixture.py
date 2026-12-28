"""Synthetic Exposome Evidence Atlas parquet export (same columns as
exposomeql's scripts/exposomeatlas-etl.ts output). Usage: python3 make_evidence_fixture.py <out_dir>"""
import os, sys
import duckdb

out = sys.argv[1]
os.makedirs(out, exist_ok=True)
con = duckdb.connect()
con.execute("""CREATE TABLE ent AS SELECT * FROM (VALUES
  ('ATX-LBXBCD','exposure','Cadmium, blood','metals','CHEBI:22977','CHEBI','exact',0.9,'mapped','iri'),
  ('ATO-LBXGLU','phenotype','Fasting glucose','metabolic','EFO:0004465','EFO','exact',0.9,'mapped','iri'),
  ('ATO-BMXBMI','phenotype','Body mass index','anthropometric','EFO:0004340','EFO','exact',0.9,'mapped','iri'),
  ('EAX-0001','exposure','Cadmium','metals','CHEBI:22977','CHEBI','exact',0.9,'mapped','iri'),
  ('EAO-0001','phenotype','Glucose level','metabolic','EFO:0004465','EFO','exact',0.9,'mapped','iri'),
  ('EAO-0002','phenotype','BMI','anthropometric','EFO:0004340','EFO','exact',0.9,'mapped','iri'),
  ('EAX-0166','exposure','Cotinine','smoking',NULL,NULL,NULL,NULL,NULL,'iri'),
  ('EAO-0003','phenotype','Type 2 diabetes','metabolic','MONDO:0005148','MONDO','exact',0.9,'mapped','iri')
) t(entity_id, kind, label, category, ontology_curie, ontology, ontology_match, ontology_confidence, ontology_status, iri)""")
rows = []
def a(i, ex, exc, ph, phc, est, direction, paper, cohort, kind, nh, src='literature'):
    rows.append(f"('A{i}','{ex}','x','c',{exc},'exact','{ph}','y','c',{phc},'exact','β',{est},NULL,NULL,0.95,NULL,true,'{direction}','{src}','l','g','{paper}','cit','10.1/{paper}',2020,'{cohort}','{cohort}','{kind}',{nh},'iri')")
# cadmium -> glucose: 3 papers, 3 cohorts, positive (supports the planted signal)
a(1,'EAX-0001',"'CHEBI:22977'",'EAO-0001',"'EFO:0004465'",0.1,'positive','P1','UKB','cohort','false')
a(2,'EAX-0001',"'CHEBI:22977'",'EAO-0001',"'EFO:0004465'",0.2,'positive','P2','EPIC','cohort','false')
a(3,'EAX-0001',"'CHEBI:22977'",'EAO-0001',"'EFO:0004465'",0.0,'null','P3','HELIX','cohort','false')
a(4,'EAX-0001',"'CHEBI:22977'",'EAO-0001',"'EFO:0004465'",0.3,'positive','P4','NHANES','cohort','true')
# cotinine -> BMI: negative, matched through the manual map (no CURIE)
a(5,'EAX-0166','NULL','EAO-0002',"'EFO:0004340'",-0.1,'negative','P5','UKB','cohort','false')
a(6,'EAX-0166','NULL','EAO-0002',"'EFO:0004340'",-0.2,'negative','P6','NHS','cohort','false')
# cadmium -> type 2 diabetes: a related outcome for glucose, reached only through a 'related' map row
a(8,'EAX-0001',"'CHEBI:22977'",'EAO-0003',"'MONDO:0005148'",1.3,'positive','P7','ARIC','cohort','false')
# an nhanes_atlas-layer row that must be ignored
a(7,'ATX-LBXBCD',"'CHEBI:22977'",'ATO-LBXGLU',"'EFO:0004465'",-0.5,'negative','PA0','NHANES','cohort','true','nhanes_atlas')
con.execute(f"""CREATE TABLE ass AS SELECT * FROM (VALUES {','.join(rows)}) t(assoc_id, exposure_id, exposure, exposure_category, exposure_curie,
  exposure_ontology_match, phenotype_id, phenotype, phenotype_category, phenotype_curie, phenotype_ontology_match, metric, estimate, ci_lower,
  ci_upper, ci_level, p_fdr, passed_fdr, direction, evidence_source, evidence_label, generated_by, paper_id, citation, doi, year, cohort_raw,
  cohort, cohort_kind, nhanes_based, iri)""")
con.execute(f"COPY ent TO '{out}/atlas_entities.parquet' (FORMAT parquet)")
con.execute(f"COPY ass TO '{out}/atlas_associations.parquet' (FORMAT parquet)")
print("evidence fixture written to", out)

# ---- CTD fixture: cadmium (D002104) and lead (D007854), in <data dir>/ctd/parquet ----
ctd = os.path.join(os.path.dirname(os.path.dirname(out)), "ctd", "parquet")
os.makedirs(ctd, exist_ok=True)
con.execute("""CREATE TABLE ctd_chem_disease AS SELECT * FROM (VALUES
  ('D002104','Cadmium','7440-43-9','Diabetes Mellitus, Type 2','MESH:D003924','marker/mechanism','','','','11111|22222'),
  ('D002104','Cadmium','7440-43-9','Hyperglycemia','MESH:D006943','marker/mechanism','','','','33333'),
  ('D002104','Cadmium','7440-43-9','Insulin Resistance','MESH:D007333','','SLC30A8','42.5','',''),
  ('D002104','Cadmium','7440-43-9','Kidney Diseases','MESH:D007674','marker/mechanism','','','','44444'),
  ('D002104','Cadmium','7440-43-9','Neoplasms','MESH:D009369','marker/mechanism','','','','55555'),
  ('D007854','Lead','7439-92-1','Hyperglycemia','MESH:D006943','','GPX1','17.25','','')
) t(mesh_id, chemical_name, cas, disease_name, disease_id, direct_evidence, inference_gene_symbol, inference_score, omim_ids, pubmed_ids)""")
con.execute("""CREATE TABLE ctd_chem_gene AS SELECT * FROM (VALUES
  ('D002104','Cadmium','7440-43-9','MT1A','4489','Homo sapiens','9606','increases expression','increases^expression','1'),
  ('D002104','Cadmium','7440-43-9','MT1A','4489','Homo sapiens','9606','affects binding','affects^binding','2'),
  ('D002104','Cadmium','7440-43-9','HMOX1','3162','Homo sapiens','9606','increases expression','increases^expression','3'),
  ('D002104','Cadmium','7440-43-9','Mt1','17748','Mus musculus','10090','increases expression','increases^expression','4'),
  ('D007854','Lead','7439-92-1','ALAD','210','Homo sapiens','9606','decreases activity','decreases^activity','5')
) t(mesh_id, chemical_name, cas, gene_symbol, gene_id, organism, organism_id, interaction, interaction_actions, pubmed_ids)""")
con.execute("""CREATE TABLE ctd_chem_pathway AS SELECT * FROM (VALUES
  ('D002104','Cadmium','7440-43-9','Metallothioneins bind metals','REACT:R-HSA-5661231','1e-20','1e-18','12','40','400'),
  ('D002104','Cadmium','7440-43-9','Oxidative stress response','REACT:R-HSA-9818027','1e-9','1e-7','8','40','400'),
  ('D002104','Cadmium','7440-43-9','Not enriched','REACT:R-HSA-0','0.4','0.9','1','40','400')
) t(mesh_id, chemical_name, cas, pathway_name, pathway_id, p_value, corrected_p_value, target_genes, gene_count, total_genes)""")
for t in ("ctd_chem_disease", "ctd_chem_gene", "ctd_chem_pathway"):
    con.execute(f"COPY {t} TO '{ctd}/{t}.parquet' (FORMAT parquet)")
print("ctd fixture written to", ctd)
