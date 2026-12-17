#!/usr/bin/env python3
"""
Generates test_failures_backlog.md with a categorized, detailed backlog of all failing tests
from the VHDL-2008 test suite against Zeno.
"""

import os
import csv
import re
from collections import defaultdict

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
BASE_DIR = os.path.abspath(os.path.join(SCRIPT_DIR, '..'))
CASES_SRC = os.path.join(BASE_DIR, 'vhdl2008-grammar-test-suite', 'vhdl2008_grammar_test', 'test_case_db', 'cases_src')
FAILURES_CSV = os.path.join(BASE_DIR, 'vhdl2008_failures.csv')
RESULTS_MD = os.path.join(BASE_DIR, 'vhdl2008_test_results.md')
OUTPUT_MD = os.path.join(BASE_DIR, 'test_failures_backlog.md')

def extract_meta(filepath):
    case_id = os.path.splitext(os.path.basename(filepath))[0]
    focus = ''
    exp = ''
    rule_id = ''
    std_ref = ''
    if not os.path.isfile(filepath):
        return case_id, rule_id, std_ref, focus, exp
    try:
        with open(filepath, 'r', encoding='utf-8', errors='ignore') as f:
            for _ in range(30):
                line = f.readline()
                if not line:
                    break
                line = line.strip()
                if line.startswith('--'):
                    if 'Case ID:' in line:
                        case_id = line.split('Case ID:', 1)[1].strip()
                    elif 'Related Rule ID:' in line or 'BNF Production:' in line:
                        rule_id = line.split(':', 1)[1].strip() if not rule_id else rule_id
                    elif 'Standard Reference:' in line:
                        std_ref = line.split('Standard Reference:', 1)[1].strip()
                    elif 'Test Focus:' in line:
                        focus = line.split('Test Focus:', 1)[1].strip()
                    elif 'Expected Result:' in line:
                        exp = line.split('Expected Result:', 1)[1].strip()
    except Exception:
        pass
    return case_id, rule_id, std_ref, focus, exp

def clean_text(s):
    if not s:
        return ""
    s = s.replace('|', '\\|').replace('\n', ' ').strip()
    return re.sub(r'\s+', ' ', s)

def load_test_results(results_file):
    stats = {}
    if not os.path.isfile(results_file):
        return stats
    try:
        with open(results_file, 'r', encoding='utf-8') as f:
            for line in f:
                line = line.strip()
                if line.startswith('- **Total Tests**:'):
                    m = re.search(r'\d+', line)
                    if m:
                        stats['total'] = int(m.group())
                elif line.startswith('- **Passed**:'):
                    m = re.search(r'(\d+)\s*\(\*{0,2}([\d\.]+)%\*{0,2}\)', line)
                    if m:
                        stats['passed'] = int(m.group(1))
                        stats['pass_rate'] = float(m.group(2))
                elif line.startswith('- **Failed**:'):
                    m = re.search(r'(\d+)\s*\(\*{0,2}([\d\.]+)%\*{0,2}\)', line)
                    if m:
                        stats['failed'] = int(m.group(1))
                        stats['fail_rate'] = float(m.group(2))
    except Exception as e:
        print(f"Warning: Could not read {results_file}: {e}")
    return stats

def main():
    if not os.path.isfile(FAILURES_CSV):
        print(f"ERROR: Failures CSV not found at {FAILURES_CSV}")
        return

    with open(FAILURES_CSV, 'r', encoding='utf-8') as f:
        rows = list(csv.DictReader(f))

    print(f"Loaded {len(rows)} failure rows from {FAILURES_CSV}.")

    # Load metadata for each row
    for r in rows:
        fp = os.path.join(CASES_SRC, r['relpath'])
        case_id, rule_id, std_ref, focus, exp = extract_meta(fp)
        r['case_id'] = case_id
        r['rule_id'] = rule_id
        r['std_ref'] = std_ref
        r['focus'] = focus
        r['expected'] = exp
        r['rel_doc_path'] = f"vhdl2008-grammar-test-suite/vhdl2008_grammar_test/test_case_db/cases_src/{r['relpath']}"

    ams_kw_tests = []
    v2019_tests = []
    suite_quirk_tests = []
    pos_tests = []
    neg_tests = []

    limit_cases = {
        'TC_SUBPROGRAM_STATEMENT_PART_SYN_008',
        'TC_EXIT_STATEMENT_SYN_004',
        'TC_REPORT_STATEMENT_SYN_004',
        'TC_RETURN_STATEMENT_SYN_004'
    }

    v2019_rules = [
        ('TC_ABSTRACT_LITERAL_SMN_2', "VHDL-2019 mandates 64-bit INTEGER minimum range (-2^63 to 2^63-1). 2147483648 (2^31) is legal in VHDL-2019 (IEEE 1076-2019 §5.2.3.1)."),
        ('TC_GENERIC_LIST_SNN_004', "VHDL-2019 allows an optional trailing semicolon after the last generic interface declaration (LCS-2016-071a)."),
        ('TC_PORT_LIST_SNN_004', "VHDL-2019 allows an optional trailing semicolon after the last port interface declaration (LCS-2016-071a)."),
        ('TC_SUBPROGRAM_HEADER_SNN_004', "VHDL-2019 allows an optional trailing semicolon after the last parameter in a subprogram header (LCS-2016-071a)."),
        ('TC_COMPONENT_DECLARATION_SNN_007', "VHDL-2019 makes the 'component' keyword optional in 'end [component];' (LCS-2016-055a)."),
        ('TC_ENTITY_HEADER_SMN_002', "VHDL-2019 allows generic interface unconstrained array types to type entity ports without an explicit constraint (LCS-2016-059)."),
    ]

    suite_quirk_rules = [
        ('TC_LITERAL_SNN_004', "D\"1010\" is a valid decimal bit-string literal in VHDL-2008 & 2019 (IEEE 1076 §15.8). Test author incorrectly assumed D was illegal."),
        ('TC_BIT_STRING_LITERAL_SNN_004', "0B\"1\" is a valid null array bit-string per IEEE 1076 §15.8. Length prefix 0 is explicitly permitted."),
        ('TC_GRAPHIC_CHARACTER_SNN_004', "Backslash is a standard basic_graphic_character (ASCII 0x5C) legal in string literals."),
        ('TC_TOOL_DIRECTIVE_SMN_001', "IEEE 1076 §15.11 permits implementations to ignore unknown backtick tool directives without error."),
        ('TC_ARRAY_ELEMENT_RESOLUTION_SEM_001', "Test contains invalid VHDL: assigns between distinct array types 'bus_array' and 'bit_vector' without type conversion. GHDL also rejects this test with type mismatch."),
        ('TC_CHOICES_SYN_003', "Upstream test suite syntax error: '\"0100\" | \"1000\" when \"10\"' places '|' before 'when' rather than separating choices after 'when'. GHDL rejects with: 'when' expected after waveform."),
        ('TC_RECORD_CONSTRAINT_SEM_001', "Upstream test suite syntax error: uses '=>' in record constraint 't_rec(width => 10, depth => 5)'. IEEE 1076 record constraints do not use '=>'. GHDL rejects with: incorrect constraint for a subtype."),
        ('TC_RECORD_CONSTRAINT_SEM_002', "Upstream test suite syntax error: uses '=>' in record constraint 't_wide(x => 0 to 255, y => 0 to 255)'. IEEE 1076 record constraints do not use '=>'. GHDL rejects with: incorrect constraint for a subtype."),
        ('TC_RECORD_ELEMENT_CONSTRAINT_SEM_001', "Upstream test suite syntax error: uses '=>' in record constraint 't_rec(id(0 to 7) => (others => 0))'. IEEE 1076 record constraints do not use '=>'. GHDL rejects with: incorrect constraint for a subtype."),
        ('TC_CONFIGURATION_DECLARATION_SEM_001', "Upstream test suite syntax error: missing 'end for;' closure for architecture block configuration (IEEE 1076 §3.4.2)."),
        ('TC_CONFIGURATION_DECLARATION_SEM_002', "Upstream test suite syntax error: missing 'end for;' closures for component configurations (IEEE 1076 §3.4.3)."),
        ('TC_CONFIGURATION_DECLARATION_SYN_008', "Upstream test suite syntax error: missing 'end for;' closure for architecture block configuration (IEEE 1076 §3.4.2)."),
        ('TC_RECORD_RESOLUTION_SEM_002', "Upstream test suite order error: function 'resolve_int' references 'int_vec' before 'type int_vec' is declared (IEEE 1076 §12.3)."),
        ('TC_RESOLUTION_INDICATION_SEM_002', "Upstream test suite order error: function 'max_of' references 'int_vec' before 'type int_vec' is declared (IEEE 1076 §12.3)."),
        ('TC_SUBPROGRAM_DECLARATION_SNN_004', "Upstream negative test contains valid VHDL ('procedure p_reset(signal q : out bit; constant level : in bit)'), missing the intended invalid 'variable' mode."),
        ('TC_SUBPROGRAM_SPECIFICATION_SNN_002', "Upstream negative test contains valid VHDL ('function f_ok(x : integer) return integer'), missing the intended return-type omission."),
        ('TC_FORCE_ASSIGNMENT_SNN_001', "Statement 's_data <= 42;' is a valid sequential signal assignment; test only comments that 'force' is absent."),
        ('TC_CONDITIONAL_FORCE_ASSIGNMENT_SNN_001', "Statement 's_bad <= 10 when true else 20;' is a valid VHDL-2008 sequential conditional signal assignment (IEEE 1076 §10.5.3)."),
        ('TC_SELECTED_FORCE_ASSIGNMENT_SNN_003', "Statement 'with s_sel select s_target <= 10 when others;' is a valid VHDL-2008 sequential selected signal assignment (IEEE 1076 §10.5.4)."),
        ('TC_PACKAGE_BODY_DECLARATIVE_ITEM_SMN_001', "Declaring a private helper subprogram ('f_orphan') inside a package body without a public declaration is valid VHDL (IEEE 1076 §4.8)."),
        ('TC_PROTECTED_TYPE_DECLARATION_SEM_001', "Overloading protected type methods ('update(integer)' vs 'update(real)') is valid VHDL (IEEE 1076 §5.6.2)."),
        ('TC_RANGE_SEM_001', "Using non-static port bounds ('for i in lo to hi loop') in a sequential loop statement is valid VHDL (IEEE 1076 §10.10)."),
        ('TC_SEM_SCOPE_003_SMN_002', "Inner process variable 's_shared' legitimately hides architecture signal 's_shared' in VHDL (IEEE 1076 §12.3)."),
        ('TC_PARAMETER_SPECIFICATION_SMN_002', "For-loop parameter 'i' legitimately shadows outer process variable 'i' in VHDL (IEEE 1076 §10.10 / §12.3)."),
        ('TC_RECORD_RESOLUTION_SMN_001', "Test itself notes the construct is valid ('this should be OK as the name disambiguates'); single resolution function matches VHDL rules."),
        ('TC_ACCESS_TYPE_DEFINITION_SMN_001', "Null access dereference ('sv.all') is a simulation-time error, not a static semantic error."),
        ('TC_DIRECTION_SMN_001', "Null slice 'data_out(6 to 0) <= data_in(6 to 0)' on a downto array is legal zero-length assignment in VHDL."),
        ('TC_BLOCK_CONFIGURATION_SNN_004', "Intentional relaxation: trailing simple component_configuration may omit 'end for;' inside block_configuration."),
        ('TC_SLICE_NAME_SNN_004', "Intentional Zeno extension: supports reverse array slicing (e.g., 'v(3 downto 1)' on '0 to 4')."),
        ('TC_PACKAGE_DECLARATIVE_ITEM_SNN_003', "Intentional simulator relaxation: supports non-protected 'shared variable' declarations."),
        ('TC_CONTEXT_CLAUSE_SMN_002', "Intentional simulator relaxation: accepts arbitrary 'library' logical names without pre-registered external mapping."),
        ('TC_LIBRARY_CLAUSE_SMN_001', "Intentional simulator relaxation: accepts arbitrary 'library' logical names without pre-registered external mapping."),
        ('TC_LIBRARY_CLAUSE_SMN_002', "Intentional simulator relaxation: accepts arbitrary 'library' logical names without pre-registered external mapping."),
    ]

    def match_rule(rel, rules):
        for pat, reason in rules:
            if pat in rel:
                return reason
        return None

    for r in rows:
        rel = r['relpath']
        ftype = r['type']

        # Check AMS keyword collision (4 tests)
        if any(x in rel for x in limit_cases):
            ams_kw_tests.append(r)
        elif (reason := match_rule(rel, v2019_rules)) is not None:
            r['reason_why_valid'] = reason
            v2019_tests.append(r)
        elif (reason := match_rule(rel, suite_quirk_rules)) is not None:
            r['reason_why_valid'] = reason
            suite_quirk_tests.append(r)
        elif ftype in ('SYN', 'SEM'):
            pos_tests.append(r)
        else:
            neg_tests.append(r)

    print(f"Categorized:")
    print(f"  AMS keyword collision tests: {len(ams_kw_tests)}")
    print(f"  VHDL-2019 intentional compliance tests: {len(v2019_tests)}")
    print(f"  Test-suite bugs / runtime / policy quirks: {len(suite_quirk_tests)}")
    print(f"  Legitimate positive failures: {len(pos_tests)}")
    print(f"  Negative permissive failures: {len(neg_tests)}")
    print(f"  Total: {len(ams_kw_tests) + len(v2019_tests) + len(suite_quirk_tests) + len(pos_tests) + len(neg_tests)}")

    # Cluster positive tests
    pos_clusters = defaultdict(list)
    for r in pos_tests:
        err = r['error']
        rel = r['relpath']
        sub = rel.split('/')[1] if len(rel.split('/')) > 1 else 'root'

        if 'found TKeyword \"for\"' in err or any(k in sub for k in ['configuration_specification', 'compound_configuration_specification', 'simple_configuration_specification', 'binding_indication', 'component_specification', 'instantiation_list', 'verification_unit']):
            pos_clusters['A01_config_spec'].append(r)
        elif any(k in sub for k in ['conditional_force', 'selected_force', 'force_assignment', 'simple_force', 'force_mode', 'simple_release']):
            pos_clusters['A02_force_release'].append(r)
        elif any(k in sub for k in ['selected_waveform', 'selected_signal', 'selected_waveforms', 'conditional_waveform', 'conditional_signal', 'conditional_waveforms']) or 'found TKeyword \"with\"' in err:
            pos_clusters['A03_seq_with_select'].append(r)
        elif 'found TKeyword \"disconnect\"' in err or any(k in sub for k in ['disconnection_specification', 'guarded_signal_specification', 'signal_list']):
            pos_clusters['A04_disconnect_spec'].append(r)
        elif 'block_statement' in sub or 'found TIdent \"s_latch\"' in err or 'found TIdent \"s_q\"' in err:
            pos_clusters['A05_guarded_assign'].append(r)
        elif any(k in sub for k in ['record_resolution', 'record_element_resolution', 'array_element_resolution']):
            pos_clusters['A06_record_resolution'].append(r)
        elif any(k in sub for k in ['case_generate', 'if_generate', 'generate_statement_body', 'generate_specification']):
            pos_clusters['A07_generate_body'].append(r)
        elif 'operator_symbol' in sub or 'alias_designator' in sub or 'TString \"+\"' in err:
            pos_clusters['A08_operator_symbols'].append(r)
        elif any(k in sub for k in ['concurrent_assertion_statement', 'concurrent_procedure_call_statement', 'concurrent_signal_assignment_statement', 'entity_statement']) or 'found TKeyword \"assert\"' in err:
            pos_clusters['A09_postponed_concurrent'].append(r)
        elif any(k in sub for k in ['group_constituent', 'group_template', 'group_declaration', 'entity_class_entry', 'entity_class_entry_list']):
            pos_clusters['A10_group_decl'].append(r)
        elif any(k in sub for k in ['external_constant', 'external_signal', 'external_variable', 'relative_pathname']):
            pos_clusters['A11_external_names'].append(r)
        elif 'found TKeyword \"package\"' in err or 'secondary_unit' in sub:
            pos_clusters['A12_local_packages'].append(r)
        elif 'found TKeyword \"port\"' in err or 'interface_signal_declaration' in sub:
            pos_clusters['A13_interface_bus'].append(r)
        elif 'Ambiguous selected name' in err or 'use_clause' in sub:
            pos_clusters['A14_use_clause'].append(r)
        elif 'PatternMatchFail' in err or 'formal_part' in sub:
            pos_clusters['A15_pattern_crash'].append(r)
        else:
            pos_clusters['A16_other_pos'].append(r)

    cluster_info = {
        'A01_config_spec': {
            'name': 'Configuration Specifications (`for ... use ...;`)',
            'cause': 'Zeno\'s `parseDecl` in [`src/Zeno/Frontend/Parser.hs:1951`](src/Zeno/Frontend/Parser.hs#L1951) does not include `parseConfigSpec`. Configuration specifications (`for inst_list : comp use ...;`) inside architecture or block declarative parts are rejected.',
            'fix': 'Add `parseConfigurationSpecification` to `parseDecl`. Parse `for <insts> : <comp> use <entity_aspect> [generic map (...)] [port map (...)];` without expecting `end for;`.'
        },
        'A02_force_release': {
            'name': 'Force & Release Signal Assignment Syntax Inversion',
            'cause': 'Parser syntax bug: In [`src/Zeno/Frontend/Parser.hs:1258`](src/Zeno/Frontend/Parser.hs#L1258), `parseForceStmt` expects `force [in|out] target <= value;`, whereas IEEE 1076-2008/2019 §10.5.2 specifies `target <= force [force_mode] value;` and `target <= release [force_mode];`.',
            'fix': 'Update `parseSigAssign` to parse optional `force [in|out]` on the right-hand side of `<=` and handle `target <= release [in|out];`.'
        },
        'A03_seq_with_select': {
            'name': 'Sequential Selected & Conditional Signal Assignments (`with ... select`)',
            'cause': 'Parser bug: In [`src/Zeno/Frontend/Parser.hs:1037`](src/Zeno/Frontend/Parser.hs#L1037) (`parseSeqWithSelect`), `target <- parseExpr` was used instead of `parseName` / `parseAggregate`. `parseExpr` greedily consumes `<=` as the relational less-than-or-equal operator, causing the assignment statement to fail.',
            'fix': 'Change `target <- parseExpr` to `target <- (EName <$> parseName) <|> (EAggregate <$> parseAggregate)` (matching concurrent `parseSelectSigAssign` at line 1805).'
        },
        'A04_disconnect_spec': {
            'name': 'Disconnection Specifications (`disconnect ... after ...;`)',
            'cause': 'Missing parser support for disconnection specifications in `parseDecl` ([`src/Zeno/Frontend/Parser.hs:1951`](src/Zeno/Frontend/Parser.hs#L1951)), e.g. `disconnect signal_list : type_mark after time_expression;` (IEEE 1076-2008 §7.3.3 / 2019 §7.4).',
            'fix': 'Add `parseDisconnectionSpec` to `parseDecl` in `Parser.hs`.'
        },
        'A05_guarded_assign': {
            'name': 'Guarded Signal Assignments & Block Statements',
            'cause': 'Missing `guarded` keyword support in concurrent signal assignment parser ([`src/Zeno/Frontend/Parser.hs:1868`](src/Zeno/Frontend/Parser.hs#L1868)). Assignments inside blocks like `s <= guarded d;` fail with parse error.',
            'fix': 'Add optional `keyword "guarded"` to `parseConcSigAssign` and propagate `isGuarded` flag to AST.'
        },
        'A06_record_resolution': {
            'name': 'Subtype Composite & Record Resolution Indications',
            'cause': 'In [`src/Zeno/Frontend/Parser.hs:1410`](src/Zeno/Frontend/Parser.hs#L1410), `parseSubtypeInd` only parses simple parenthesized resolution functions `(resolve_func) type_name`. It fails on record element resolution `(field_name resolve_func) record_type`.',
            'fix': 'Enhance `parseSubtypeInd` to parse record element resolution lists `(elem_name [resolution_indication], ...)`.'
        },
        'A07_generate_body': {
            'name': 'Generate Statement Alternative Closing Bodies',
            'cause': 'In [`src/Zeno/Frontend/Parser.hs:1584`](src/Zeno/Frontend/Parser.hs#L1584), `parseGenCase` and `parseGenIf` do not allow generate alternative branches to terminate with `end [alternative_label];` before the subsequent branch.',
            'fix': 'Add optional `keyword "end" >> optional (keyword "generate" <|> identifier) >> symbol ";"` to generate alternatives.'
        },
        'A08_operator_symbols': {
            'name': 'Operator Symbols as Prefix Calls and Aliases',
            'cause': 'In [`src/Zeno/Frontend/Parser.hs:569`](src/Zeno/Frontend/Parser.hs#L569), `parseName` does not treat string literals (operator symbols like `"+"`) as function call targets `"+"(a, b)` or in alias declarations `alias "+" is ...`.',
            'fix': 'Allow string literal operator names as prefix names in expressions and alias designators.'
        },
        'A09_postponed_concurrent': {
            'name': 'Backtracking Bug on `postponed` Concurrent Statements',
            'cause': 'Parser backtracking bug: In [`src/Zeno/Frontend/Parser.hs:1757`](src/Zeno/Frontend/Parser.hs#L1757), `parseProcessStmt` consumes `keyword "postponed"` without `try`. When followed by `assert`, `call`, or `<=`, it fails without backtracking to `parseConcAssertStmt` or others.',
            'fix': 'Wrap `keyword "postponed"` with `try` or unify postponed statement prefix parsing.'
        },
        'A10_group_decl': {
            'name': 'Group Templates & Declarations (`<>` entries)',
            'cause': 'Missing support for box `<>` in group template declarations `group template_name is (entity_class <>);` in [`src/Zeno/Frontend/Parser.hs:2629`](src/Zeno/Frontend/Parser.hs#L2629).',
            'fix': 'Update `parseGroupDecl` and group template parsers to accept `<>`.'
        },
        'A11_external_names': {
            'name': 'External Names with Upward Relative Pathnames (`^.`)',
            'cause': 'In [`src/Zeno/Frontend/Parser.hs:569`](src/Zeno/Frontend/Parser.hs#L569), `parseName` handles `.` (absolute) and `@` (package), but does not parse `^.` for upward relative paths (e.g. `<<constant ^.^.sig : type>>`).',
            'fix': 'Add `symbol "^"` path parsing to `parseExternalName` / `parseName`.'
        },
        'A12_local_packages': {
            'name': 'Package Declarations & Bodies in Declarative Parts',
            'cause': '`parseDecl` does not include `parsePackageDecl` or `parsePackageBody`. In VHDL-2008 & 2019, packages may be declared locally in architecture declarative parts.',
            'fix': 'Add `parsePackageDecl` and `parsePackageBody` as valid alternatives in `parseDecl`.'
        },
        'A13_interface_bus': {
            'name': 'Interface Port `bus` Modifier',
            'cause': '[`src/Zeno/Frontend/Parser.hs:446`](src/Zeno/Frontend/Parser.hs#L446) (`parseIObjDecl`) does not parse the optional `[ bus ]` keyword on port declarations (`data : inout std_logic_vector bus;`).',
            'fix': 'Add optional `keyword "bus"` parsing to `parseIObjDecl`.'
        },
        'A14_use_clause': {
            'name': 'Overloaded Subprogram `use` Clause Resolution',
            'cause': 'In [`src/Zeno/Semantic/Analyzer.hs`](src/Zeno/Semantic/Analyzer.hs), importing an overloaded function name (e.g. `use ieee.std_logic_1164.to_stdlogicvector;`) fails with `"Ambiguous selected name"` instead of importing all overloads.',
            'fix': 'Allow `use` clauses to import all homographs when selecting a subprogram by name.'
        },
        'A15_pattern_crash': {
            'name': 'Semantic Analyzer Crash (PatternMatchFail)',
            'cause': 'Uncaught exception in [`src/Zeno/Semantic/Expr.hs:334`](src/Zeno/Semantic/Expr.hs#L334): `Non-exhaustive patterns in function handleNamedMap` when elaborating named associations.',
            'fix': 'Add missing pattern match cases to `handleNamedMap` in `src/Zeno/Semantic/Expr.hs`.'
        },
        'A16_other_pos': {
            'name': 'Miscellaneous Positive Syntax & Semantic Errors',
            'cause': 'Various smaller parser and semantic check omissions (range attributes, aggregate targets, delay mechanisms).',
            'fix': 'See individual test breakdowns below.'
        }
    }

    # Group negative tests by chapter
    neg_by_chapter = defaultdict(list)
    for r in neg_tests:
        neg_by_chapter[r['chapter']].append(r)

    # Read test results stats
    stats = load_test_results(RESULTS_MD)
    total_tests = stats.get('total', 5185)
    total_failed = stats.get('failed', len(rows))
    total_passed = stats.get('passed', total_tests - total_failed)
    pass_rate = stats.get('pass_rate', (total_passed / total_tests * 100) if total_tests else 0)
    fail_rate = stats.get('fail_rate', (total_failed / total_tests * 100) if total_tests else 0)
    all_chapters = sorted(set(r['chapter'] for r in rows))

    # Determine active positive clusters with sequential numbering
    active_pos_cids = [cid for cid in sorted(pos_clusters.keys()) if len(pos_clusters[cid]) > 0]
    titles = {}
    for idx, cid in enumerate(active_pos_cids, 1):
        titles[cid] = f"A.{idx} {cluster_info[cid]['name']}"

    # Build Markdown document
    lines = []
    lines.append("# Zeno VHDL-2008 Test Failures Backlog & Resolution Roadmap")
    lines.append("")
    lines.append(f"This document provides an exhaustive, classified inventory of all **{len(rows)} failing tests** from the [VHDL-2008 Grammar & Semantic Test Suite](https://github.com/aaazcy/vhdl2008-grammar-test-suite.git) executed against Zeno.")
    lines.append("")
    lines.append("## Executive Summary")
    lines.append("")
    lines.append(f"- **Total Test Suite**: {total_tests:,} tests across {len(all_chapters)} IEEE 1076 chapters")
    lines.append(f"- **Passed**: {total_passed:,} tests (**{pass_rate:.1f}%**)")
    lines.append(f"- **Failed**: {total_failed:,} tests (**{fail_rate:.1f}%**)")
    lines.append("")
    lines.append("### High-Level Classification of Failures")
    lines.append("")
    lines.append("| Classification Category | Test Count | Description | Priority |")
    lines.append("| :--- | :---: | :--- | :--- |")
    lines.append(f"| **Category A: Legitimate Positive Parser/Semantic Bugs** | **{len(pos_tests)}** | Valid VHDL-2008 & VHDL-2019 code rejected by Zeno. Real compiler/parser bugs. | **High (Core Functionality)** |")
    lines.append(f"| **Category B: Permissive Validation in Negative Tests** | **{len(neg_tests)}** | Invalid code accepted without error. Missing semantic/syntax rejection checks. | **Medium (Validation)** |")
    lines.append(f"| **Category C.1: VHDL-2019 Intentional Compliance** | **{len(v2019_tests)}** | Valid IEEE 1076-2019 constructs flagged as illegal only by VHDL-2008 negative tests. | **Informational (VHDL-2019)** |")
    lines.append(f"| **Category C.2: Test-Suite Bugs, Runtime & Policies** | **{len(suite_quirk_tests)}** | Invalid/valid-mislabeled suite tests, runtime-only errors, or intentional Zeno relaxations. | **Informational (Not a Bug)** |")
    lines.append(f"| **Category D: VHDL-AMS Keyword Collisions** | **{len(ams_kw_tests)}** | Digital tests using `limit` (reserved keyword in IEEE 1076.1 AMS). | **Informational (Expected AMS Diff)** |")
    lines.append(f"| **Total** | **{len(rows)}** | | |")
    lines.append("")
    lines.append("### Status & Top Impact Areas")
    lines.append("")
    if pos_tests:
        lines.append(f"Among the **{len(pos_tests)} remaining legitimate positive failures (Category A)**, the top impact areas to target next are:")
        top_cids = sorted([c for c in active_pos_cids if c != 'A16_other_pos'], key=lambda k: len(pos_clusters[k]), reverse=True)
        for rank, cid in enumerate(top_cids[:5], 1):
            cname = cluster_info[cid]['name']
            cnt = len(pos_clusters[cid])
            lines.append(f"{rank}. **{cname}**: {cnt} tests")
    else:
        lines.append("All legitimate positive syntax and semantic tests in the suite are passing (`0` Category A failures).")
    lines.append("")
    lines.append("---")
    lines.append("")
    lines.append("## Table of Contents")
    lines.append("")
    lines.append(f"1. [Category A: Legitimate Positive Parser & Semantic Bugs ({len(pos_tests)} tests)](#category-a-legitimate-positive-parser--semantic-bugs)")
    for cid in active_pos_cids:
        title = titles[cid]
        lines.append(f"   - [{title} ({len(pos_clusters[cid])} tests)](#{cid.lower()})")
    lines.append(f"2. [Category C & D: VHDL-2019 Compliance, Suite Quirks & AMS Keywords ({len(v2019_tests) + len(suite_quirk_tests) + len(ams_kw_tests)} tests)](#category-c--d-vhdl-2019-features-ams-keywords--suite-quirks)")
    lines.append(f"   - [C.1: VHDL-2019 Compliance ({len(v2019_tests)} tests)](#category-c1-vhdl-2019-compliance)")
    lines.append(f"   - [C.2: Upstream Test-Suite Bugs, Runtime Checks & Simulator Policies ({len(suite_quirk_tests)} tests)](#category-c2-suite-bugs-runtime--policies)")
    lines.append(f"3. [Category B: Permissive Syntax and Semantic Checking in Negative Tests ({len(neg_tests)} tests)](#category-b-permissive-syntax-and-semantic-checking-in-negative-tests)")
    for ch in sorted(neg_by_chapter.keys()):
        lines.append(f"   - [Chapter: `{ch}` ({len(neg_by_chapter[ch])} tests)](#neg-{ch.lower()})")
    lines.append("")
    lines.append("---")
    lines.append("")

    # Section 1: Positive Bugs
    lines.append(f"# Category A: Legitimate Positive Parser & Semantic Bugs ({len(pos_tests)} tests)")
    lines.append("")
    lines.append("These tests represent valid VHDL code that is strictly conforming under both IEEE 1076-2008 and IEEE 1076-2019. Each cluster represents a specific bug or omission in Zeno.")
    lines.append("")

    for cid in active_pos_cids:
        title = titles[cid]
        cinfo = cluster_info[cid]
        items = pos_clusters[cid]
        lines.append(f"## <a id=\"{cid.lower()}\"></a>{title}")
        lines.append("")
        lines.append(f"- **Failing Tests**: {len(items)}")
        lines.append(f"- **Root Cause**: {cinfo['cause']}")
        lines.append(f"- **Recommended Fix**: {cinfo['fix']}")
        lines.append("")
        lines.append("| Test File / Case ID | Type | Standard Ref | Test Focus | Error Message in Zeno |")
        lines.append("| :--- | :---: | :--- | :--- | :--- |")
        for r in sorted(items, key=lambda x: x['relpath']):
            cid_str = f"[`{r['case_id']}`]({r['rel_doc_path']})"
            std = clean_text(r['std_ref'])
            foc = clean_text(r['focus'])[:85]
            err = clean_text(r['error'])[:70]
            lines.append(f"| {cid_str} | {r['type']} | {std} | {foc} | `{err}` |")
        lines.append("")

    lines.append("---")
    lines.append("")

    # Section 2: Non-failures / VHDL-2019
    non_bug_total = len(v2019_tests) + len(suite_quirk_tests) + len(ams_kw_tests)
    lines.append(f"# <a id=\"category-c--d-vhdl-2019-features-ams-keywords--suite-quirks\"></a>Category C & D: VHDL-2019 Compliance, Suite Quirks & AMS Keywords ({non_bug_total} tests)")
    lines.append("")
    lines.append(f"The following {non_bug_total} test failures in the suite are **NOT legitimate bugs in Zeno**. They arise from intentional IEEE 1076-2019 compliance, IEEE 1076.1 AMS keyword reservations, runtime-only/permissive policies, or errors in the upstream test suite.")
    lines.append("")
    lines.append(f"### <a id=\"category-c1-vhdl-2019-compliance\"></a>Category C.1: VHDL-2019 Intentional Compliance ({len(v2019_tests)} tests)")
    lines.append("")
    lines.append("| Test File / Case ID | Type | VHDL-2019 Rule / Why Valid in Zeno | Standard Context |")
    lines.append("| :--- | :---: | :--- | :--- |")
    for r in sorted(v2019_tests, key=lambda x: x['relpath']):
        cid_str = f"[`{r['case_id']}`]({r['rel_doc_path']})"
        reason = clean_text(r.get('reason_why_valid', ''))
        std = clean_text(r['std_ref'])
        lines.append(f"| {cid_str} | {r['type']} | {reason} | {std} |")
    lines.append("")
    lines.append(f"### <a id=\"category-c2-suite-bugs-runtime--policies\"></a>Category C.2: Upstream Test-Suite Bugs, Runtime Checks & Policies ({len(suite_quirk_tests)} tests)")
    lines.append("")
    lines.append("| Test File / Case ID | Type | Reason Accepted by Zeno / Why Not a Bug | Standard Context |")
    lines.append("| :--- | :---: | :--- | :--- |")
    for r in sorted(suite_quirk_tests, key=lambda x: x['relpath']):
        cid_str = f"[`{r['case_id']}`]({r['rel_doc_path']})"
        reason = clean_text(r.get('reason_why_valid', ''))
        std = clean_text(r['std_ref'])
        lines.append(f"| {cid_str} | {r['type']} | {reason} | {std} |")
    lines.append("")
    lines.append(f"### Category D: VHDL-AMS Reserved Keyword Collisions ({len(ams_kw_tests)} tests)")
    lines.append("")
    lines.append("Because Zeno is a VHDL-AMS simulator, its lexer reserves the keyword `limit` for AMS step limits (IEEE 1076.1 §5.4). In standard digital VHDL, `limit` is a normal identifier.")
    lines.append("")
    lines.append("| Test File / Case ID | Type | Identifier in Code | Zeno Error |")
    lines.append("| :--- | :---: | :--- | :--- |")
    for r in sorted(ams_kw_tests, key=lambda x: x['relpath']):
        cid_str = f"[`{r['case_id']}`]({r['rel_doc_path']})"
        err = clean_text(r['error'])[:70]
        lines.append(f"| {cid_str} | {r['type']} | `limit` used as port/variable/parameter name | `{err}` |")
    lines.append("")

    lines.append("---")
    lines.append("")

    # Section 3: Negative tests
    lines.append(f"# <a id=\"category-b-permissive-syntax-and-semantic-checking-in-negative-tests\"></a>Category B: Permissive Syntax and Semantic Checking in Negative Tests ({len(neg_tests)} tests)")
    lines.append("")
    lines.append(f"These {len(neg_tests)} tests contain code that is intentionally illegal in VHDL-2008 and VHDL-2019. Zeno failed these tests because it accepted them without raising an error (`FAIL: improperly_accepted`).")
    lines.append("")
    lines.append("While these do not prevent valid designs from simulating, implementing strict validation ensures Zeno rejects non-conforming VHDL code.")
    lines.append("")

    for ch in sorted(neg_by_chapter.keys()):
        ch_items = neg_by_chapter[ch]
        lines.append(f"## <a id=\"neg-{ch.lower()}\"></a>Chapter: `{ch}` ({len(ch_items)} tests)")
        lines.append("")
        lines.append("| Test File / Case ID | Type | Rule / Standard Ref | What Was Supposed to Be Rejected |")
        lines.append("| :--- | :---: | :--- | :--- |")
        for r in sorted(ch_items, key=lambda x: x['relpath']):
            cid_str = f"[`{r['case_id']}`]({r['rel_doc_path']})"
            rule = clean_text(r['rule_id'] or r['std_ref'])
            foc = clean_text(r['focus'] or r['expected'])[:95]
            lines.append(f"| {cid_str} | {r['type']} | {rule} | {foc} |")
        lines.append("")

    with open(OUTPUT_MD, 'w', encoding='utf-8') as f_out:
        f_out.write('\n'.join(lines))

    print(f"Successfully generated {OUTPUT_MD} ({len(lines)} lines).")

if __name__ == '__main__':
    main()
