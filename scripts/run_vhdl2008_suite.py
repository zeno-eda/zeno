#!/usr/bin/env python3
"""
Zeno VHDL-2008 Grammar and Semantic Test Suite Runner
Runs Zeno against test cases from https://github.com/aaazcy/vhdl2008-grammar-test-suite.git

Test categories:
  SYN: Positive Syntax (must parse successfully)
  SNN: Negative Syntax (must be rejected during lexing/parsing)
  SEM: Positive Semantic (must elaborate/analyze successfully)
  SMN: Negative Semantic (must be rejected during semantic analysis)
"""

import os
import sys
import re
import csv
import time
import glob
import shutil
import argparse
import subprocess
from datetime import datetime
from concurrent.futures import ProcessPoolExecutor, as_completed
from collections import defaultdict, Counter

BASE_DIR = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..'))


def _is_executable(path):
    return bool(path) and os.path.isfile(path) and os.access(path, os.X_OK)


def find_zeno_binary(explicit_path=None):
    if explicit_path:
        expanded = os.path.expanduser(explicit_path)
        if _is_executable(expanded):
            return os.path.abspath(expanded)
        which_explicit = shutil.which(explicit_path)
        if which_explicit:
            return os.path.abspath(which_explicit)
        return None

    for var in ("ZENO_BIN", "ZENO_CMD"):
        env_val = os.environ.get(var, "").strip()
        if env_val:
            expanded = os.path.expanduser(env_val)
            if _is_executable(expanded):
                return os.path.abspath(expanded)
            which_env = shutil.which(env_val)
            if which_env:
                return os.path.abspath(which_env)
            return None

    # Try cabal list-bin exe:zeno
    try:
        res = subprocess.run(
            ["cabal", "list-bin", "exe:zeno"],
            cwd=BASE_DIR,
            capture_output=True,
            text=True,
            timeout=15,
        )
        if res.returncode == 0:
            lines = [ln.strip() for ln in res.stdout.splitlines() if ln.strip()]
            if lines and _is_executable(lines[-1]):
                return os.path.abspath(lines[-1])
    except Exception:
        pass

    # Search build directories under repository root
    candidates = []
    for build_dir_name in ("dist-newstyle", "dist-mcabal"):
        build_dir = os.path.join(BASE_DIR, build_dir_name)
        if os.path.isdir(build_dir):
            for pattern in ("build/**/zeno", "build/**/zeno.exe", "**/build/**/zeno", "**/build/**/zeno.exe"):
                for match in glob.glob(os.path.join(build_dir, pattern), recursive=True):
                    if _is_executable(match):
                        candidates.append(os.path.abspath(match))
    if candidates:
        return max(candidates, key=os.path.getmtime)

    # Check PATH
    p = shutil.which("zeno")
    if p:
        return os.path.abspath(p)

    return None

def classify_type(filename):
    if '_SYN_' in filename:
        return 'SYN'
    if '_SNN_' in filename:
        return 'SNN'
    if '_SMN_' in filename:
        return 'SMN'
    if '_SEM_' in filename:
        return 'SEM'
    return 'UNK'

def read_header_case_type(filepath):
    try:
        with open(filepath, 'r', encoding='utf-8', errors='replace') as f:
            case_type = None
            expected_error = False
            for _ in range(25):
                line = f.readline()
                if not line:
                    break
                m = re.search(r'--\s*Case Type:\s*(\w+)', line, re.IGNORECASE)
                if m:
                    case_type = m.group(1).capitalize()
                m_exp = re.search(r'--\s*Expected Result:\s*(.*)', line, re.IGNORECASE)
                if m_exp:
                    exp_text = m_exp.group(1).lower()
                    if any(w in exp_text for w in ('error', 'fail', 'illegal', 'invalid', 'reject')):
                        expected_error = True
            if case_type:
                return case_type
            if expected_error:
                return 'Negative'
    except Exception:
        pass
    return None

def resolve_type(filename, filepath):
    ftype = classify_type(filename)
    header = read_header_case_type(filepath)
    if not header:
        return ftype
    if header == 'Negative':
        if ftype == 'SEM':
            return 'SMN'
        if ftype == 'SYN':
            return 'SNN'
    if header == 'Positive' and ftype in ('SNN', 'SMN'):
        return 'SYN'
    return ftype

def run_single_test(zeno_bin, filepath, ftype, timeout=15):
    filename = os.path.basename(filepath)
    try:
        res = subprocess.run(
            [zeno_bin, filepath],
            capture_output=True,
            text=True,
            timeout=timeout,
            encoding='utf-8',
            errors='replace'
        )
        rc = res.returncode
        out = (res.stdout or '') + '\n' + (res.stderr or '')
        timed_out = False
    except subprocess.TimeoutExpired:
        rc = -99
        out = "TIMEOUT"
        timed_out = True
    except Exception as e:
        rc = -1
        out = str(e)
        timed_out = False

    success = (rc == 0)

    if timed_out:
        verdict = 'FAIL'
        stage = 'timeout'
        err_msg = 'Simulation/Parsing Timeout (> 15s)'
    elif ftype in ('SYN', 'SEM'):
        verdict = 'PASS' if success else 'FAIL'
        stage = 'ok' if success else 'parse_or_semantic_error'
        err_msg = '' if success else extract_error_summary(out)
    elif ftype in ('SNN', 'SMN'):
        # Negative tests MUST fail (non-zero exit code)
        verdict = 'PASS' if not success else 'FAIL'
        stage = 'correctly_rejected' if not success else 'improperly_accepted'
        err_msg = 'Expected rejection but Zeno succeeded without error' if success else ''
    else:
        verdict = 'UNK'
        stage = 'unknown'
        err_msg = ''

    return {
        'file': filename,
        'filepath': filepath,
        'type': ftype,
        'verdict': verdict,
        'stage': stage,
        'error': err_msg,
        'returncode': rc
    }

ANSI_ESCAPE_RE = re.compile(r'\x1B(?:[@-Z\\-_]|\[[0-?]*[ -/]*[@-~])')

def strip_ansi(text):
    return ANSI_ESCAPE_RE.sub('', text)

def extract_error_summary(output):
    cleaned = strip_ansi(output)
    lines = [l.strip() for l in cleaned.split('\n') if l.strip()]
    for l in lines:
        if 'Error:' in l or 'error:' in l or 'Parse Error' in l or 'Lexical Error' in l or 'Semantic Error' in l:
            # clean up leading file paths
            if ':' in l:
                parts = l.split(':', 3)
                return parts[-1].strip() if len(parts) >= 4 else l
            return l
    if lines:
        return lines[0][:120]
    return "Unknown error"

def main():
    parser = argparse.ArgumentParser(description="Zeno VHDL-2008 Test Runner")
    parser.add_argument("--zeno-bin", type=str, default=None, help="Path to zeno binary")
    parser.add_argument("--suite-dir", type=str, default="vhdl2008-grammar-test-suite", help="Path to test suite repo")
    parser.add_argument("--chapter", type=str, default=None, help="Filter by chapter prefix (e.g. ch03 or ch03_design_entities)")
    parser.add_argument("--type", type=str, default=None, choices=["SYN", "SNN", "SEM", "SMN"], help="Filter by test type")
    parser.add_argument("--limit", type=int, default=0, help="Limit number of tests to run (0 = unlimited)")
    parser.add_argument("--workers", type=int, default=min(32, os.cpu_count() or 8), help="Number of concurrent worker processes")
    parser.add_argument("--report-md", type=str, default="vhdl2008_test_results.md", help="Output markdown report path")
    parser.add_argument("--failures-csv", type=str, default="vhdl2008_failures.csv", help="Output failures CSV path")
    parser.add_argument("--timeout", type=int, default=15, help="Per-test timeout in seconds")

    args = parser.parse_args()

    zeno_bin = find_zeno_binary(args.zeno_bin)
    if not zeno_bin:
        print("ERROR: Could not find 'zeno' binary. Please build it first with 'cabal build' or specify --zeno-bin.")
        sys.exit(1)

    print(f"Using Zeno binary: {zeno_bin}")

    cases_src = os.path.join(args.suite_dir, "vhdl2008_grammar_test", "test_case_db", "cases_src")
    if not os.path.isdir(cases_src):
        print(f"ERROR: Test directory not found: {cases_src}")
        sys.exit(1)

    # Collect files
    test_files = []
    for root, _, files in os.walk(cases_src):
        for f in sorted(files):
            if f.endswith('.vhd'):
                fp = os.path.join(root, f)
                ftype = resolve_type(f, fp)
                rel = os.path.relpath(fp, cases_src).replace('\\', '/')
                ch = rel.split('/')[0]

                if args.chapter and not ch.startswith(args.chapter):
                    continue
                if args.type and ftype != args.type:
                    continue

                test_files.append((fp, rel, ch, ftype))

    if args.limit > 0:
        test_files = test_files[:args.limit]

    total_tests = len(test_files)
    if total_tests == 0:
        print("No test files matched the specified criteria.")
        sys.exit(0)

    print(f"Starting test run: {total_tests} files across {args.workers} workers...")
    start_time = time.time()

    results = []
    done = 0
    with ProcessPoolExecutor(max_workers=args.workers) as pool:
        futures = {
            pool.submit(run_single_test, zeno_bin, fp, ftype, args.timeout): (fp, rel, ch, ftype)
            for fp, rel, ch, ftype in test_files
        }

        for fut in as_completed(futures):
            fp, rel, ch, ftype = futures[fut]
            try:
                res = fut.result()
                res['relpath'] = rel
                res['chapter'] = ch
                results.append(res)
            except Exception as e:
                results.append({
                    'file': os.path.basename(fp),
                    'filepath': fp,
                    'relpath': rel,
                    'chapter': ch,
                    'type': ftype,
                    'verdict': 'FAIL',
                    'stage': 'crash',
                    'error': str(e),
                    'returncode': -1
                })
            done += 1
            if done % 500 == 0 or done == total_tests:
                elapsed = time.time() - start_time
                rate = done / elapsed if elapsed > 0 else 0
                print(f"  Progress: {done}/{total_tests} tests completed ({done*100//total_tests}%) [{rate:.1f} tests/s]", flush=True)

    total_time = time.time() - start_time
    print(f"\nCompleted {total_tests} tests in {total_time:.2f}s (avg {total_time/total_tests*1000:.2f}ms per test)\n")

    # Aggregate results
    by_type = defaultdict(lambda: Counter())
    by_chapter = defaultdict(lambda: Counter())
    failures = []

    for r in results:
        t = r['type']
        ch = r['chapter']
        v = r['verdict']
        by_type[t][v] += 1
        by_chapter[ch][v] += 1
        if v == 'FAIL':
            failures.append(r)

    total_pass = sum(c['PASS'] for c in by_type.values())
    total_fail = sum(c['FAIL'] for c in by_type.values())
    overall_rate = (total_pass / total_tests * 100) if total_tests else 0

    # Console Summary
    print("=" * 70)
    print(f" ZENO VHDL-2008 GRAMMAR & SEMANTIC TEST RESULTS")
    print("=" * 70)
    print(f" Total Tests Run : {total_tests}")
    print(f" Passed          : {total_pass} ({overall_rate:.1f}%)")
    print(f" Failed          : {total_fail} ({100 - overall_rate:.1f}%)")
    print(f" Total Time      : {total_time:.2f}s")
    print("-" * 70)
    print(f" {'Category':<8} | {'Total':<6} | {'Passed':<6} | {'Failed':<6} | {'Pass Rate':<10}")
    print("-" * 70)
    for t in ['SYN', 'SNN', 'SEM', 'SMN']:
        c = by_type[t]
        p = c['PASS']
        f = c['FAIL']
        tot = p + f
        rate = f"{p/tot*100:.1f}%" if tot > 0 else "N/A"
        print(f" {t:<8} | {tot:<6} | {p:<6} | {f:<6} | {rate:<10}")
    print("-" * 70)
    print(f" {'Chapter':<32} | {'Total':<6} | {'Passed':<6} | {'Failed':<6} | {'Pass Rate':<10}")
    print("-" * 70)
    for ch in sorted(by_chapter.keys()):
        c = by_chapter[ch]
        p = c['PASS']
        f = c['FAIL']
        tot = p + f
        rate = f"{p/tot*100:.1f}%" if tot > 0 else "N/A"
        print(f" {ch:<32} | {tot:<6} | {p:<6} | {f:<6} | {rate:<10}")
    print("=" * 70)

    # Write Failures CSV
    with open(args.failures_csv, 'w', newline='', encoding='utf-8') as f:
        writer = csv.DictWriter(f, fieldnames=['type', 'chapter', 'relpath', 'file', 'stage', 'error'])
        writer.writeheader()
        for r in sorted(failures, key=lambda x: (x['chapter'], x['relpath'])):
            writer.writerow({
                'type': r['type'],
                'chapter': r['chapter'],
                'relpath': r['relpath'],
                'file': r['file'],
                'stage': r['stage'],
                'error': r['error']
            })
    print(f"Failures recorded in: {args.failures_csv}")

    # Generate Markdown Report
    md_lines = [
        "# Zeno VHDL-2008 Grammar & Semantic Test Report",
        "",
        f"- **Date**: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}",
        f"- **Zeno Binary**: `{zeno_bin}`",
        f"- **Total Tests**: {total_tests}",
        f"- **Passed**: {total_pass} (**{overall_rate:.1f}%**)",
        f"- **Failed**: {total_fail} (**{100 - overall_rate:.1f}%**)",
        f"- **Execution Time**: {total_time:.2f} seconds ({total_time/total_tests*1000:.2f} ms/test)",
        "",
        "## Summary by Test Type",
        "",
        "| Category | Description | Total | Passed | Failed | Pass Rate |",
        "| :--- | :--- | :---: | :---: | :---: | :---: |",
    ]

    type_descs = {
        'SYN': 'Positive Syntax (valid syntax must compile)',
        'SNN': 'Negative Syntax (invalid syntax must be rejected)',
        'SEM': 'Positive Semantic (valid semantics must compile)',
        'SMN': 'Negative Semantic (semantic errors must be rejected)',
        'UNK': 'Unknown Category'
    }

    for t in ['SYN', 'SNN', 'SEM', 'SMN']:
        c = by_type[t]
        p = c['PASS']
        f = c['FAIL']
        tot = p + f
        rate = f"{p/tot*100:.1f}%" if tot > 0 else "-"
        md_lines.append(f"| **{t}** | {type_descs[t]} | {tot} | {p} | {f} | **{rate}** |")

    md_lines.extend([
        "",
        "## Summary by Chapter",
        "",
        "| Chapter | Total | Passed | Failed | Pass Rate |",
        "| :--- | :---: | :---: | :---: | :---: |",
    ])

    for ch in sorted(by_chapter.keys()):
        c = by_chapter[ch]
        p = c['PASS']
        f = c['FAIL']
        tot = p + f
        rate = f"{p/tot*100:.1f}%" if tot > 0 else "-"
        md_lines.append(f"| `{ch}` | {tot} | {p} | {f} | **{rate}** |")

    md_lines.extend([
        "",
        "## Top Syntax/Parser Error Categories (`SYN` & `SEM`)",
        "",
        "| Occurrences | Error Message Summary |",
        "| :---: | :--- |",
    ])

    pos_failures = [r for r in failures if r['type'] in ('SYN', 'SEM')]
    err_counts = Counter(r['error'][:100] for r in pos_failures if r['error'])
    for err, count in err_counts.most_common(15):
        md_lines.append(f"| {count} | `{err}` |")

    md_lines.extend([
        "",
        f"Detailed per-test failure breakdown is available in [`{args.failures_csv}`]({args.failures_csv}).",
        ""
    ])

    with open(args.report_md, 'w', encoding='utf-8') as f:
        f.write('\n'.join(md_lines))
    print(f"Markdown report generated: {args.report_md}\n")

if __name__ == '__main__':
    main()
