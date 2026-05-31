#!/usr/bin/env python3
"""
DSP eDSL Compiler Project Verification Script
This script verifies the project structure and code syntax.
"""

import json
import os
import sys
from pathlib import Path

PROJECT_ROOT = Path(__file__).parent

def check_file_exists(filepath):
    """Check if a file exists and return its size."""
    p = PROJECT_ROOT / filepath
    if p.exists():
        size = p.stat().st_size
        return True, size
    return False, 0

def check_python_syntax(filepath):
    """Check Python syntax."""
    import py_compile
    try:
        py_compile.compile(str(PROJECT_ROOT / filepath), doraise=True)
        return True, "OK"
    except Exception as e:
        return False, str(e)

def check_javascript_syntax(filepath):
    """Check JavaScript syntax using Node.js."""
    import subprocess
    try:
        result = subprocess.run(
            ['node', '--check', str(PROJECT_ROOT / filepath)],
            capture_output=True, text=True, timeout=10
        )
        if result.returncode == 0:
            return True, "OK"
        else:
            return False, result.stderr.strip()
    except Exception as e:
        return False, str(e)

def check_json_syntax(filepath):
    """Check JSON syntax."""
    try:
        with open(PROJECT_ROOT / filepath, 'r', encoding='utf-8') as f:
            json.load(f)
        return True, "OK"
    except Exception as e:
        return False, str(e)

def check_haskell_syntax(filepath):
    """Check Haskell file structure (basic check)."""
    try:
        with open(PROJECT_ROOT / filepath, 'r', encoding='utf-8') as f:
            content = f.read()
        # Basic checks for Haskell files
        checks = [
            ('module declaration', 'module ' in content),
            ('import statements', 'import ' in content),
        ]
        # Check for language pragmas
        if filepath.endswith('.hs'):
            pragmas = [p for p in ['{-# LANGUAGE', '#-}'] if p in content]
            checks.append(('language pragmas', len(pragmas) >= 2))
        all_passed = all(c[1] for c in checks)
        failed = [c[0] for c in checks if not c[1]]
        if all_passed:
            return True, "OK"
        else:
            return False, f"Missing: {', '.join(failed)}"
    except Exception as e:
        return False, str(e)

def check_elm_syntax(filepath):
    """Check Elm file structure (basic check)."""
    try:
        with open(PROJECT_ROOT / filepath, 'r', encoding='utf-8') as f:
            content = f.read()
        # Basic checks for Elm files
        checks = [
            ('module declaration', 'module ' in content),
            ('import statements', 'import ' in content),
        ]
        all_passed = all(c[1] for c in checks)
        failed = [c[0] for c in checks if not c[1]]
        if all_passed:
            return True, "OK"
        else:
            return False, f"Missing: {', '.join(failed)}"
    except Exception as e:
        return False, str(e)

def main():
    print("=" * 70)
    print("DSP eDSL Compiler Project Verification")
    print("=" * 70)
    print()

    # Define files to check
    files = [
        # Haskell backend
        ('haskell/stack.yaml', 'yaml', check_json_syntax),
        ('haskell/package.yaml', 'yaml', check_json_syntax),
        ('haskell/src/DSP/Types.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/EDSL.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/TypeCheck.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/CodeGen/LLVM.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/Optimizer/ConstProp.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/Optimizer/DCE.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/Optimizer/LoopUnroll.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/Optimizer/Pipeline.hs', 'haskell', check_haskell_syntax),
        ('haskell/src/DSP/JSON.hs', 'haskell', check_haskell_syntax),
        ('haskell/app/Main.hs', 'haskell', check_haskell_syntax),
        # Elm frontend
        ('elm/elm.json', 'json', check_json_syntax),
        ('elm/src/Main.elm', 'elm', check_elm_syntax),
        ('elm/src/Model.elm', 'elm', check_elm_syntax),
        ('elm/src/Update.elm', 'elm', check_elm_syntax),
        ('elm/src/View.elm', 'elm', check_elm_syntax),
        # Web frontend
        ('web/index.html', 'html', None),
        ('web/styles.css', 'css', None),
        ('web/app.js', 'javascript', check_javascript_syntax),
        ('web/server.py', 'python', check_python_syntax),
    ]

    print("File Structure Check:")
    print("-" * 70)
    print(f"{'File':<50} {'Status':<10} {'Size':>10}")
    print("-" * 70)

    all_exist = True
    for filepath, filetype, _ in files:
        exists, size = check_file_exists(filepath)
        status = "✓" if exists else "✗"
        if not exists:
            all_exist = False
        print(f"{filepath:<50} {status:<10} {size:>10} bytes")

    print()
    print("Code Syntax Check:")
    print("-" * 70)
    print(f"{'File':<50} {'Type':<12} {'Status':<10}")
    print("-" * 70)

    all_syntax_ok = True
    for filepath, filetype, check_func in files:
        if check_func is None:
            print(f"{filepath:<50} {filetype:<12} {'Skipped':<10}")
            continue
        exists, _ = check_file_exists(filepath)
        if not exists:
            print(f"{filepath:<50} {filetype:<12} {'Missing':<10}")
            all_syntax_ok = False
            continue
        ok, msg = check_func(filepath)
        status = "✓" if ok else "✗"
        if not ok:
            all_syntax_ok = False
        print(f"{filepath:<50} {filetype:<12} {status:<10}")
        if not ok:
            print(f"  Error: {msg}")

    print()
    print("=" * 70)
    print("SUMMARY")
    print("=" * 70)
    print()

    total_files = len(files)
    existing_files = sum(1 for f, _, _ in files if check_file_exists(f)[0])
    checked_files = sum(1 for _, _, c in files if c is not None)
    syntax_ok_files = sum(1 for f, t, c in files if c is not None and check_file_exists(f)[0] and c(f)[0])

    print(f"Total files:      {total_files}")
    print(f"Existing files:   {existing_files}/{total_files}")
    print(f"Syntax checked:   {syntax_ok_files}/{checked_files}")
    print()

    if all_exist and all_syntax_ok:
        print("✓ All files exist and syntax checks passed!")
        print()
        print("Next steps:")
        print("  1. Install Haskell Stack: https://docs.haskellstack.org/")
        print("  2. Install Elm: https://guide.elm-lang.org/install/")
        print("  3. Build Haskell backend:")
        print(f"     cd {PROJECT_ROOT / 'haskell'}")
        print("     stack build")
        print("     stack install")
        print("  4. Build Elm frontend:")
        print(f"     cd {PROJECT_ROOT / 'elm'}")
        print("     elm make src/Main.elm --output=../web/elm.js")
        print("  5. Start server:")
        print(f"     cd {PROJECT_ROOT / 'web'}")
        print("     python server.py")
        print("  6. Open http://localhost:8000 in your browser")
    else:
        print("✗ Some checks failed. Please review the output above.")
        sys.exit(1)

    print()
    print("=" * 70)

if __name__ == "__main__":
    main()
