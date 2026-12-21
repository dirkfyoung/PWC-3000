#!/usr/bin/env python3
import argparse
import csv
import math
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
TEST_DATA = Path(__file__).resolve().parent
BUILD_SCRIPT = ROOT / "PRZM-VVWM" / "build_gfortran.sh"
EXECUTABLE = ROOT / "PRZM-VVWM" / "build" / "PRZM-VVWM"
EXPECTED_OUTPUTS = {
    "test_summary.txt": "test_summary.txt",
    "test_summary_WPEZ.txt": "test_summary_WPEZ.txt",
    "test_summary_tpez.txt": "test_summary_tpez.txt",
    "test_medians_Pond.txt": "test_medians_Pond.txt",
    "test_medians_wpez.txt": "test_medians_wpez.txt",
    "test_medians_tpez.txt": "test_medians_tpez.txt",
}
ROW_ID = re.compile(r"^\d+_")
COMPACT_EXPONENT = re.compile(r"^([+-]?(?:\d+(?:\.\d*)?|\.\d+))([+-]\d{2,3})$")


def parse_number(field: str) -> float:
    value = field.strip().replace("D", "E").replace("d", "e")
    match = COMPACT_EXPONENT.fullmatch(value)
    if match:
        value = f"{match.group(1)}E{match.group(2)}"
    return float(value)


def read_data_rows(path: Path) -> dict[str, list[float]]:
    rows = {}
    with path.open(newline="") as output_file:
        for row in csv.reader(output_file):
            if not row or not ROW_ID.match(row[0].strip()):
                continue
            row_id = row[0].strip()
            rows[row_id] = [parse_number(field) for field in row[1:] if field.strip()]
    return rows


def compare_output(
    expected_path: Path, actual_path: Path, compare_values: bool
) -> list[str]:
    expected_rows = read_data_rows(expected_path)
    actual_rows = read_data_rows(actual_path)
    errors = []

    if expected_rows.keys() != actual_rows.keys():
        errors.append(
            f"{actual_path.name}: row IDs differ "
            f"(expected {len(expected_rows)}, got {len(actual_rows)})"
        )
        return errors

    for row_id, expected_values in expected_rows.items():
        actual_values = actual_rows[row_id]
        if len(expected_values) != len(actual_values):
            errors.append(
                f"{actual_path.name}: {row_id} has {len(actual_values)} values; "
                f"expected {len(expected_values)}"
            )
            continue

        if not compare_values:
            continue

        for column, (expected, actual) in enumerate(
            zip(expected_values, actual_values), start=1
        ):
            if math.isnan(expected) and math.isnan(actual):
                continue
            if not math.isclose(expected, actual, rel_tol=1e-3, abs_tol=1e-10):
                errors.append(
                    f"{actual_path.name}: {row_id}, value {column}: "
                    f"expected {expected:g}, got {actual:g}"
                )

    if len(errors) > 10:
        omitted = len(errors) - 10
        errors = errors[:10] + [
            f"{actual_path.name}: {omitted} additional value mismatches omitted"
        ]

    return errors


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Build PRZM-VVWM and compare its Linux output with the testing fixtures."
    )
    parser.add_argument(
        "--dynamic",
        action="store_true",
        help="build with dynamically linked GNU Fortran and GCC runtimes",
    )
    parser.add_argument(
        "--compare-windows-reference",
        action="store_true",
        help="also compare numerical results with the checked-in Windows reference outputs",
    )
    args = parser.parse_args()

    build_command = [str(BUILD_SCRIPT)]
    if args.dynamic:
        build_command.append("--dynamic")
    subprocess.run(build_command, cwd=ROOT, check=True)

    with tempfile.TemporaryDirectory(prefix="przm-vvwm-test-") as temporary_directory:
        run_directory = Path(temporary_directory)
        shutil.copytree(TEST_DATA / "Scenarios", run_directory / "Scenarios")

        input_lines = (TEST_DATA / "PRZMVVWM.txt").read_text().splitlines()
        input_lines[1] = f"{run_directory}/"
        input_lines[3] = f"{run_directory / 'Scenarios'}/"
        input_lines = [
            line.replace(".\\Scenarios\\", "Scenarios/") for line in input_lines
        ]
        input_file = run_directory / "PRZMVVWM.txt"
        input_file.write_text("\n".join(input_lines) + "\n")

        result = subprocess.run(
            [str(EXECUTABLE), str(input_file)],
            cwd=run_directory,
            capture_output=True,
            text=True,
        )
        if result.returncode:
            print(result.stdout, end="", file=sys.stderr)
            print(result.stderr, end="", file=sys.stderr)
            print(f"PRZM-VVWM exited with status {result.returncode}", file=sys.stderr)
            return result.returncode

        errors = []
        for expected_name, actual_name in EXPECTED_OUTPUTS.items():
            expected_path = TEST_DATA / expected_name
            actual_path = run_directory / actual_name
            if not expected_path.is_file():
                errors.append(f"Missing expected test output: {expected_path}")
            elif not actual_path.is_file():
                errors.append(f"PRZM-VVWM did not create {actual_name}")
            else:
                errors.extend(
                    compare_output(
                        expected_path,
                        actual_path,
                        compare_values=args.compare_windows_reference,
                    )
                )

        if errors:
            print("\n".join(errors), file=sys.stderr)
            print(result.stdout, end="", file=sys.stderr)
            print("Linux regression tests failed.", file=sys.stderr)
            return 1

    print(f"Linux smoke tests passed ({len(EXPECTED_OUTPUTS)} output files).")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
