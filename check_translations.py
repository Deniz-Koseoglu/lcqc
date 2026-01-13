#!/usr/bin/env python3
"""
Script to check missing or incomplete translations in R shiny app
Checks for i18n$t(), i18n_r()$t(), and t() calls in R files
Compares against translation.json for missing entries or incomplete tr/ru translations
"""

import os
import re
import json
from pathlib import Path
from typing import Dict, List, Set, Tuple


def load_translations(i18n_dir: str) -> Tuple[Set[str], Dict[str, Dict[str, str]]]:
    """
    Load all JSON files in i18n directory and return:
    - Set of English texts
    - Dictionary mapping English text to its translations
    """
    en_texts = set()
    translation_map = {}

    # Load all JSON files in i18n directory
    i18n_path = Path(i18n_dir)
    for json_file in i18n_path.glob('*.json'):
        try:
            with open(json_file, 'r', encoding='utf-8') as f:
                data = json.load(f)

            for item in data.get('translation', []):
                en_text = item.get('en', '')
                if en_text:
                    en_texts.add(en_text)
                    # Only store if not already stored or if this has more complete translations
                    if en_text not in translation_map or (item.get('tr') and item.get('ru')):
                        translation_map[en_text] = item
        except Exception as e:
            print(f"Warning: Could not load {json_file}: {e}")
            continue

    return en_texts, translation_map


def extract_translation_calls(file_path: str) -> List[str]:
    """
    Extract all text from i18n$t(), i18n_r()$t(), and t() calls in R file
    """
    with open(file_path, 'r', encoding='utf-8', errors='ignore') as f:
        content = f.read()

    texts = []

    # Pattern for i18n$t("text") or i18n$t('text')
    pattern1 = r'i18n\$t\s*\(\s*["\']([^"\']+)["\']\s*\)'
    texts.extend(re.findall(pattern1, content))

    # Pattern for t("text") or t('text')
    pattern2 = r'(?<!i18n\$)(?<!i18n_r\(\)\$)t\s*\(\s*["\']([^"\']+)["\']\s*\)'
    texts.extend(re.findall(pattern2, content))

    # Pattern for i18n_r()$t(c("text1", "text2", ...))
    pattern3 = r'i18n_r\(\)\$t\s*\(\s*c\s*\(([^)]+)\)\s*\)'
    matches = re.findall(pattern3, content)
    for match in matches:
        # Extract individual strings from c("text1", "text2", ...)
        strings = re.findall(r'["\']([^"\']+)["\']', match)
        texts.extend(strings)

    return texts


def scan_directory(base_path: str, directories: List[str], files: List[str]) -> Dict[str, List[str]]:
    """
    Scan directories and files for translation calls
    Returns: {file_path: [list of texts found]}
    """
    results = {}

    # Scan directories
    for directory in directories:
        dir_path = os.path.join(base_path, directory)
        if os.path.exists(dir_path):
            for root, _, filenames in os.walk(dir_path):
                for filename in filenames:
                    if filename.endswith('.R'):
                        file_path = os.path.join(root, filename)
                        texts = extract_translation_calls(file_path)
                        if texts:
                            # Use relative path for cleaner output
                            rel_path = os.path.relpath(file_path, base_path)
                            results[rel_path] = texts

    # Scan individual files
    for file in files:
        file_path = os.path.join(base_path, file)
        if os.path.exists(file_path) and file_path.endswith('.R'):
            texts = extract_translation_calls(file_path)
            if texts:
                rel_path = os.path.relpath(file_path, base_path)
                results[rel_path] = texts

    return results


def check_missing_translations(
    file_texts: Dict[str, List[str]],
    en_texts: Set[str],
    translation_map: Dict[str, Dict[str, str]]
) -> Dict[str, List[Tuple[str, str]]]:
    """
    Check for missing or incomplete translations
    Returns: {file_path: [(text, reason), ...]}
    """
    issues = {}

    for file_path, texts in sorted(file_texts.items()):
        file_issues = []

        for text in texts:
            if text not in en_texts:
                file_issues.append((text, "Missing in translation.json"))
            else:
                translations = translation_map[text]
                missing_langs = []

                if not translations.get('tr'):
                    missing_langs.append('tr')
                if not translations.get('ru'):
                    missing_langs.append('ru')

                if missing_langs:
                    reason = f"Missing translations: {', '.join(missing_langs)}"
                    file_issues.append((text, reason))

        if file_issues:
            issues[file_path] = file_issues

    return issues


def write_report(issues: Dict[str, List[Tuple[str, str]]], output_file: str):
    """
    Write the report to a text file
    """
    with open(output_file, 'w', encoding='utf-8') as f:
        f.write("=" * 80 + "\n")
        f.write("TRANSLATION CHECK REPORT\n")
        f.write("=" * 80 + "\n\n")

        if not issues:
            f.write("✓ No missing or incomplete translations found!\n")
            return

        total_issues = sum(len(file_issues) for file_issues in issues.values())
        f.write(f"Found {total_issues} issues in {len(issues)} files\n\n")

        for idx, (file_path, file_issues) in enumerate(issues.items(), 1):
            f.write(f"\n{'=' * 80}\n")
            f.write(f"[{idx}] {file_path}\n")
            f.write(f"{'=' * 80}\n\n")

            for text, reason in file_issues:
                f.write(f"  Text: \"{text}\"\n")
                f.write(f"  Issue: {reason}\n\n")

    print(f"Report written to: {output_file}")


def main():
    # Configuration
    base_path = Path(__file__).parent / "inst" / "shiny-app"
    i18n_dir = base_path / "www" / "i18n"

    directories_to_scan = [
        "server_modules",
        "ui_modules",
        "utils"
    ]

    files_to_scan = [
        "app.R"
    ]

    output_file = Path(__file__).parent / "translation_check_report.txt"

    # Check if i18n directory exists
    if not i18n_dir.exists():
        print(f"Error: i18n directory not found at {i18n_dir}")
        return

    print("Loading translations from all JSON files...")
    en_texts, translation_map = load_translations(str(i18n_dir))
    print(f"Loaded {len(en_texts)} translation entries from all JSON files")

    print("\nScanning files...")
    file_texts = scan_directory(str(base_path), directories_to_scan, files_to_scan)
    print(f"Scanned {len(file_texts)} files")

    print("\nChecking for missing/incomplete translations...")
    issues = check_missing_translations(file_texts, en_texts, translation_map)

    print("\nGenerating report...")
    write_report(issues, str(output_file))

    print("\nDone!")
    if issues:
        print(f"! Found issues in {len(issues)} files")
    else:
        print("All translations are complete!")


if __name__ == "__main__":
    main()
