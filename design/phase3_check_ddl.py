# Phase 3 DDL check: runs the 0001 statements of R/db_schema.R and the 0002 statements of
# design/phase3_certificates_spec.md on Python's sqlite3, then checks the refusals listed in spec 1.2.
# Usage: python -I design/phase3_check_ddl.py R/db_schema.R design/phase3_certificates_spec.md
import re, sqlite3, sys

schema_r, sql2 = sys.argv[1], sys.argv[2]
src = open(schema_r, encoding="utf-8").read()
start = src.index(".lcqc_db_sql_0001 <- c(")
end = src.index(".lcqc_db_migrations <- list(")
s0001 = re.findall(r'r"---\((.*?)\)---"', src[start:end], flags=re.S)
print("0001 statements:", len(s0001))

con = sqlite3.connect(":memory:", isolation_level=None)
con.execute("PRAGMA foreign_keys = ON")
for s in s0001:
    con.execute(s)

# The 0002 SQL is the ```sql blocks between the <!-- 0002 begin/end --> markers of the specification.
md = open(sql2, encoding="utf-8").read()
md = md[md.index("<!-- 0002 begin -->"):md.index("<!-- 0002 end -->")]
sql_lines = [l + "\n" for b in re.findall(r"```sql\n(.*?)```", md, flags=re.S) for l in b.splitlines()]
stmts, buf = [], ""
for line in sql_lines:
    if not buf and (line.startswith("--") or not line.strip()):
        continue
    buf += line
    if sqlite3.complete_statement(buf):
        stmts.append(buf.strip()); buf = ""
assert not buf.strip(), buf
print("0002 statements:", len(stmts))
con.execute("BEGIN")
for s in stmts:
    try:
        con.execute(s)
    except Exception as e:
        print("FAILED:", e, "\n", s[:300]); sys.exit(1)
con.execute("COMMIT")
print("foreign_key_check:", con.execute("PRAGMA foreign_key_check").fetchall())
print("integrity_check:", con.execute("PRAGMA integrity_check").fetchall())

T = "2027-01-14T10:00:00.000Z"
def x(sql, *p): return con.execute(sql, p)
def refuse(label, sql, *p, code=None):
    try:
        con.execute(sql, p)
    except sqlite3.DatabaseError as e:
        msg = str(e)
        ok = code is None or code in msg
        print(("ok   " if ok else "WRONG") + " refused:", label, "->", msg[:90]); return
    print("FAIL accepted:", label)

# fixtures
x("INSERT INTO product_line (name, created_at, created_by) VALUES ('C18', ?, 'u')", T)
x("INSERT INTO test_method (name, created_at, created_by) VALUES ('RP', ?, 'u')", T)
x("INSERT INTO method_version (method_id, version_no, settings_json, settings_sha256, lcqc_version, created_at, created_by) VALUES (1, 1, '{}', ?, '1.4.0', ?, 'u')", "a"*64, T)
x("INSERT INTO product (part_number, part_key, name, line_id, created_at, created_by) VALUES ('P1','p1','C18 150', 1, ?, 'u')", T)
x("INSERT INTO lot (lot_number, lot_key, line_id, created_at, created_by) VALUES ('L1','l1',1,?,'u')", T)
x("INSERT INTO lc_column (serial, serial_key, product_id, lot_id, created_at, created_by) VALUES ('S1','s1',1,1,?,'u')", T)
x("INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, added_at, added_by) VALUES (?, 'analysis', 'a/1', 10, ?, 'u')", "b"*64, T)
x("INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, added_at, added_by) VALUES (?, 'document', 'd/1', 10, ?, 'u')", "c"*64, T)
x("""INSERT INTO analysis (uid, file_sha256, column_id, method_version_id, settings_sha256, saved_at, lcqc_version, format_version,
     results_status, record_sha256, created_at, created_by) VALUES ('an1', ?, 1, 1, ?, ?, '1.4.0', 2, 'current', ?, ?, 'u')""",
  "b"*64, "a"*64, T, "d"*64, T)
# peaks and specs on the draft
x("INSERT INTO method_peak (lineage_uid, version_id, seq, name, role, target, lo, hi) VALUES ('L-u', 1, 1, 'uracil', 'void', 1.0, 0.9, 1.1)")
x("INSERT INTO method_peak (lineage_uid, version_id, seq, name, target, lo, hi) VALUES ('L-t', 1, 2, 'toluene', 5.0, 4.8, 5.2)")
x("INSERT INTO method_peak (lineage_uid, version_id, seq, name, id_by, anchor_id, target, lo, hi) VALUES ('L-n', 1, 3, 'naphthalene', 'rrt', 2, 1.4, 1.35, 1.45)")
refuse("second void marker", "INSERT INTO method_peak (lineage_uid, version_id, seq, name, role, target, lo, hi) VALUES ('L-x', 1, 4, 'thiourea', 'void', 1.0, 0.9, 1.1)", code="UNIQUE")
refuse("name differing by case", "INSERT INTO method_peak (lineage_uid, version_id, seq, name, target, lo, hi) VALUES ('L-y', 1, 5, 'TOLUENE', 5.0, 4.8, 5.2)", code="UNIQUE")
x("INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, lower, decimals) VALUES (1, 1, 'N_USP', 'peak', 3, 12000, 0)")
x("INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals) VALUES (1, 2, 'rsd_area', 'replicate', 3, 'rsdmax', 2.0, 2)")
refuse("rsdmax without B", "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, decimals) VALUES (1, 3, 'rsd_area', 'replicate', 3, 'rsdmax', 2)", code="CHECK")
refuse("rsdmax on rsd_rt", "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals) VALUES (1, 3, 'rsd_rt', 'replicate', 3, 'rsdmax', 2.0, 2)", code="CHECK")
refuse("rsdmax with 3 decimals", "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals) VALUES (1, 3, 'rsd_area', 'replicate', 3, 'rsdmax', 2.0, 3)", code="CHECK")
refuse("non-replicate spec with a rule", "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals) VALUES (1, 3, 'N_USP', 'peak', 3, 'rsdmax', 2.0, 2)", code="CHECK")
x("INSERT INTO method_version (method_id, version_no, settings_json, settings_sha256, lcqc_version, created_at, created_by) VALUES (1, 2, '{}', ?, '1.4.0', ?, 'u')", "a"*64, T)
refuse("spec naming another version's peak", "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, lower, decimals) VALUES (2, 1, 'k', 'peak', 2, 1, 1)", code="lcqc:spec_peak")
refuse("anchor in another version", "INSERT INTO method_peak (lineage_uid, version_id, seq, name, id_by, anchor_id, target, lo, hi) VALUES ('L-n', 2, 1, 'n', 'rrt', 2, 1.4, 1.3, 1.5)", code="lcqc:spec_peak")
x("UPDATE method_version SET status = 'approved', approved_at = ?, approved_by = 'u' WHERE version_id = 1", T)
refuse("window change on approved", "UPDATE method_peak SET hi = 5.3 WHERE peak_id = 2", code="identity_frozen")
refuse("lineage change on approved", "UPDATE method_peak SET lineage_uid = 'z' WHERE peak_id = 2", code="identity_frozen")
refuse("delete spec on approved", "DELETE FROM method_spec WHERE spec_id = 1", code="identity_frozen")
refuse("new spec on approved", "INSERT INTO method_spec (version_id, seq, metric, scope, lower, decimals) VALUES (1, 9, 'bp', 'column', 1, 0)", code="identity_frozen")
refuse("asym_metric change on approved", "UPDATE method_version SET asym_metric = 'Tf' WHERE version_id = 1", code="identity_frozen")
refuse("reference change on approved", "UPDATE method_version SET reference_analysis_id = 1 WHERE version_id = 1", code="identity_frozen")
# evaluations
x("INSERT INTO evaluation (analysis_id, eval_no, version_id, cause, auto_verdict, results_sha256, evaluated_at, evaluated_by, lcqc_version) VALUES (1, 1, 1, 'record', 'incomplete', ?, ?, 'u', '1.4.0')", "e"*64, T)
x("UPDATE analysis SET eval_id = 1, auto_verdict = 'incomplete' WHERE analysis_id = 1")
x("INSERT INTO analysis_ident (eval_id, peak_id, peak_no, n_candidates) VALUES (1, 2, 4, 1)")
x("INSERT INTO evaluation (analysis_id, eval_no, version_id, cause, reason, auto_verdict, results_sha256, evaluated_at, evaluated_by, lcqc_version) VALUES (1, 2, 1, 'amend', 'bp typed', 'pass', ?, ?, 'u', '1.4.0')", "f"*64, T)
x("UPDATE analysis SET eval_id = 2, auto_verdict = 'pass' WHERE analysis_id = 1")
refuse("current evaluation moved back", "UPDATE analysis SET eval_id = 1 WHERE analysis_id = 1", code="identity_frozen")
refuse("same eval_no twice", "INSERT INTO evaluation (analysis_id, eval_no, version_id, cause, auto_verdict, results_sha256, evaluated_at, evaluated_by, lcqc_version) VALUES (1, 2, 1, 'evaluate', 'pass', ?, ?, 'u', '1.4.0')", "f"*64, T, code="UNIQUE")
refuse("evaluation of neither analysis nor group", "INSERT INTO evaluation (eval_no, version_id, cause, auto_verdict, results_sha256, evaluated_at, evaluated_by, lcqc_version) VALUES (1, 1, 'record', 'pass', ?, ?, 'u', '1.4.0')", "f"*64, T, code="CHECK")
refuse("identification changed", "UPDATE analysis_ident SET peak_no = 5", code="results_immutable")
refuse("batch_id changed", "UPDATE analysis SET batch_id = 1 WHERE analysis_id = 1", code="identity_frozen")
x("SELECT * FROM v_analysis_peak_named").fetchall()
# groups
x("INSERT INTO replicate_group (column_id, method_version_id, n, members, stats_json, record_sha256, created_at, created_by) VALUES (1, 1, 2, '[]', '{}', ?, ?, 'u')", "9"*64, T)
x("UPDATE analysis SET group_id = 1 WHERE analysis_id = 1")
refuse("leaving a valid group", "UPDATE analysis SET group_id = NULL WHERE analysis_id = 1", code="lcqc:grouped")
refuse("group stats changed", "UPDATE replicate_group SET stats_json = '{\"a\":1}'", code="identity_frozen")
x("UPDATE replicate_group SET invalidated_at = ?, invalidated_by = 'u', invalid_reason = 'r'", T)
x("UPDATE analysis SET group_id = NULL WHERE analysis_id = 1")
refuse("group revalidated", "UPDATE replicate_group SET invalidated_at = NULL, invalid_reason = NULL", code="identity_frozen")
# templates, lot specs, signatories, lot properties
x("INSERT INTO cert_template (name, created_at, created_by) VALUES ('LCQC default', ?, 'u')", T)
x("INSERT INTO cert_template_version (template_id, version_no, layout_json, created_at, created_by) VALUES (1, 1, '{}', ?, 'u')", T)
x("UPDATE cert_template_version SET status = 'approved' WHERE tversion_id = 1")
refuse("approved template edited", "UPDATE cert_template_version SET layout_json = '{\"a\":1}' WHERE tversion_id = 1", code="identity_frozen")
refuse("template version inserted as approved", "INSERT INTO cert_template_version (template_id, version_no, status, layout_json, created_at, created_by) VALUES (1, 2, 'approved', '{}', ?, 'u')", T, code="status_initial")
x("INSERT INTO lot_spec_version (line_id, version_no, items_json, created_at, created_by) VALUES (1, 1, '[]', ?, 'u')", T)
x("UPDATE lot_spec_version SET status = 'approved' WHERE lspec_id = 1")
refuse("approved lot spec edited", "UPDATE lot_spec_version SET min_columns = 1 WHERE lspec_id = 1", code="identity_frozen")
x("INSERT INTO signatory (login, display_name, created_at, created_by) VALUES ('qcm', 'A. Manager', ?, 'u')", T)
refuse("signatory login changed", "UPDATE signatory SET login = 'x'", code="identity_frozen")
x("INSERT INTO lot_property (lot_id, name, value_num, updated_at, updated_by) VALUES (1, 'carbon_pct', 17.1, ?, 'u')", T)
x("UPDATE lot_property SET value_num = 17.4, updated_at = '2027-02-01T00:00:00.000Z', updated_by = 'v'")
print("history rows:", x("SELECT COUNT(*) FROM lot_property_history").fetchone()[0])
# numbering, requests, certificates
x("INSERT INTO cert_number (kind, period, seq, number, reserved_at, reserved_by) SELECT 'column_certificate', '2027', COALESCE(MAX(seq), 0) + 1, 'CC-2027-00001', ?, 'u' FROM cert_number WHERE kind = 'column_certificate' AND period = '2027'", T)
x("INSERT INTO cert_request (kind, number, column_id, tversion_id, langs, basis_json, requested_at, requested_by) VALUES ('column_certificate', 'CC-2027-00001', 1, 1, 'en', '{}', ?, 'tech')", T)
refuse("second pending request for the column", "INSERT INTO cert_request (kind, number, revision, column_id, tversion_id, langs, basis_json, requested_at, requested_by) VALUES ('column_certificate', 'CC-2027-00002', 0, 1, 1, 'en', '{}', ?, 'tech')", T, code="UNIQUE")
refuse("request inserted as approved", "INSERT INTO cert_request (kind, number, lot_id, tversion_id, langs, basis_json, requested_at, requested_by, status) VALUES ('lot_certificate', 'LC-1', 1, 1, 'en', '{}', ?, 'tech', 'approved')", T, code="status_initial")
refuse("request basis changed", "UPDATE cert_request SET basis_json = '{\"x\":1}'", code="identity_frozen")
refuse("document inserted as void", "INSERT INTO document (kind, file_sha256, status, column_id, issued_at, issued_by) VALUES ('column_certificate', ?, 'void', 1, ?, 'u')", "c"*64, T, code="status_initial")
x("INSERT INTO document (kind, file_sha256, number, column_id, issued_at, issued_by) VALUES ('column_certificate', ?, 'CC-2027-00001', 1, ?, 'qcm')", "c"*64, T)
x("UPDATE cert_request SET status = 'approved', decided_at = ?, decided_by = 'qcm', document_id = 1", T)
x("UPDATE cert_number SET document_id = 1 WHERE number = 'CC-2027-00001'")
x("""INSERT INTO certificate (document_id, request_id, tversion_id, requested_by, approved_by, approved_name, approved_at, self_approved,
     payload_json, payload_sha256, verify_code) VALUES (1, 1, 1, 'tech', 'qcm', 'A. Manager', ?, 0, '{}', ?, 'ABCD-EF01-23')""", T, "7"*64)
x("INSERT INTO certificate_test (document_id, seq, method_version_id, analysis_id, eval_id) VALUES (1, 1, 1, 1, 2)")
x("INSERT INTO certificate_file (document_id, lang, sha256, created_at, created_by) VALUES (1, 'en', ?, ?, 'qcm')", "c"*64, T)
x("INSERT INTO document_link (document_id, entity, entity_id, role) VALUES (1, 'analysis', 1, 'subject')")
refuse("number reused after use", "UPDATE cert_number SET lapsed_at = ?, lapsed_reason = 'x' WHERE number = 'CC-2027-00001'", T, code="identity_frozen")
refuse("second issued certificate for the column", "INSERT INTO document (kind, file_sha256, number, revision, column_id, issued_at, issued_by) VALUES ('column_certificate', ?, 'CC-2027-00001', 1, 1, ?, 'qcm')", "c"*64, T, code="UNIQUE")
refuse("certificate changed", "UPDATE certificate SET approved_name = 'X'", code="identity_frozen")
print("basis (decider is analysis 1, verdict NULL -> changed):", x("SELECT * FROM v_certificate_basis").fetchall())
x("UPDATE analysis SET verdict = 'pass', verdict_source = 'auto' WHERE analysis_id = 1")
print("basis after pass:", x("SELECT n_analyses_changed, n_deciders_moved, n_properties_changed FROM v_certificate_basis").fetchall())
x("""INSERT INTO analysis (uid, file_sha256, column_id, method_version_id, settings_sha256, saved_at, lcqc_version, format_version,
     results_status, record_sha256, created_at, created_by, verdict) VALUES ('an2', ?, 1, 1, ?, '2027-03-01T00:00:00.000Z', '1.4.0', 2, 'current', ?, ?, 'u', 'fail')""",
  "c"*64, "a"*64, "d"*64, T)
print("basis after a later test saved without retest_of:", x("SELECT n_analyses_changed, n_deciders_moved FROM v_certificate_basis").fetchall())
x("UPDATE document SET status = 'void', void_reason = 'wrong column' WHERE document_id = 1")
refuse("void -> issued", "UPDATE document SET status = 'issued' WHERE document_id = 1", code="status_change")
refuse("concession by nobody", "INSERT INTO concession (column_id, analysis_id, ref, reason, requested_by, approved_by, approved_name, approved_at) VALUES (1, 1, ' ', 'r', 'a', 'b', 'B', ?)", T, code="CHECK")
print("foreign_key_check:", con.execute("PRAGMA foreign_key_check").fetchall())
print("integrity_check:", con.execute("PRAGMA integrity_check").fetchall())
