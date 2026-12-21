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
from typing import Optional, Union


ROOT = Path(__file__).resolve().parents[1]
TEST_DATA = Path(__file__).resolve().parent
BUILD_SCRIPT = ROOT / "PRZM-VVWM" / "build_ifx.sh"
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
DAILY_PLOT_RECORDS = (
    "RUNF,1,TSER,1,0,1.0",
    "ESLS,1,TSER,1,0,1.0",
    "THET,1,TSER,1,0,1.0",
    "INFL,1,TSER,1,0,1.0",
    "DCON,1,TSER,1,0,1.0",
    "RFLX,1,TSER,1,0,1.0",
    "EFLX,1,TSER,1,0,1.0",
)
DAILY_PLOT_NAMES = ("RUNF", "ESLS", "THET", "INFL", "DCON", "RFLX", "EFLX")
WATERBODY_PLOT_NAMES = {
    "_parent_Pond.out": ("depth", "water concentration", "benthic concentration"),
    "_parent_WPEZ.out": (
        "depth",
        "water concentration",
        "benthic concentration",
        "total mass",
    ),
    "_parent_tpez.out": ("mass per area",),
}
EXTRA_PLOTS_LINE_INDEX = 98  # Zero-based index of the extra-plot count in the fixture.
WATERBODY_OUTPUT_LINE_INDEX = 90  # Zero-based index of the waterbody-output flag.
TimeSeriesKey = Union[tuple[int, int, int], int]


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


def read_time_series_rows(path: Path) -> list[tuple[TimeSeriesKey, list[float]]]:
    rows = []
    with path.open() as output_file:
        for line_number, line in enumerate(output_file, start=1):
            fields = line.replace(",", " ").split()
            if not fields:
                continue

            try:
                parse_number(fields[0])
            except ValueError:
                if fields[0].strip("*") == "":
                    raise ValueError(
                        f"{path.name}:{line_number}: numeric output overflow"
                    )
                continue

            date = None
            if len(fields) >= 4:
                try:
                    year, month, day = (int(field) for field in fields[:3])
                except (ValueError, OverflowError):
                    pass
                else:
                    if 1000 <= year <= 9999 and 1 <= month <= 12 and 1 <= day <= 31:
                        date = (year, month, day)

            value_fields = fields[3:] if date is not None else fields
            if not value_fields:
                continue
            try:
                values = [parse_number(field) for field in value_fields]
            except ValueError as error:
                raise ValueError(
                    f"{path.name}:{line_number}: invalid time-series value"
                ) from error
            key = date if date is not None else len(rows) + 1
            rows.append((key, values))
    return rows


def compare_daily_output(
    windows_path: Path,
    linux_path: Path,
    relative_tolerance: float,
    day_dates: Optional[dict[int, tuple[int, int, int]]] = None,
) -> list[str]:
    windows_rows = read_time_series_rows(windows_path)
    linux_rows = read_time_series_rows(linux_path)
    errors = []

    if not windows_rows:
        return [f"{windows_path.name}: no numeric time-series rows in Windows output"]
    if not linux_rows:
        return [f"{linux_path.name}: no numeric time-series rows in Linux output"]
    if len(windows_rows) != len(linux_rows):
        errors.append(
            f"{linux_path.name}: row count differs "
            f"(Windows {len(windows_rows)}, Linux {len(linux_rows)})"
        )

    value_mismatches = 0
    for row_index, (windows_row, linux_row) in enumerate(
        zip(windows_rows, linux_rows), start=1
    ):
        windows_key, windows_values = windows_row
        linux_key, linux_values = linux_row
        if windows_key != linux_key:
            if len(errors) < 10:
                errors.append(
                    f"{linux_path.name}: row {row_index} differs "
                    f"(Windows {format_row_key(windows_key, day_dates)}, "
                    f"Linux {format_row_key(linux_key, day_dates)})"
                )
            continue
        if len(windows_values) != len(linux_values):
            if len(errors) < 10:
                errors.append(
                    f"{linux_path.name}: row {windows_key} has "
                    f"{len(windows_values)} Windows and {len(linux_values)} Linux values"
                )
            continue
        if isinstance(windows_key, tuple) and len(windows_values) != len(
            DAILY_PLOT_NAMES
        ):
            if len(errors) < 10:
                errors.append(
                    f"{linux_path.name}: {windows_key} has "
                    f"{len(windows_values)} values; expected {len(DAILY_PLOT_NAMES)}"
                )
            continue

        for column, (windows_value, linux_value) in enumerate(
            zip(windows_values, linux_values), start=1
        ):
            if math.isnan(windows_value) and math.isnan(linux_value):
                continue
            if not math.isclose(
                windows_value,
                linux_value,
                rel_tol=relative_tolerance,
                abs_tol=0.0,
            ):
                value_mismatches += 1
                if len(errors) < 10:
                    name = output_value_name(windows_path, windows_key, column)
                    row_label = format_row_key(windows_key, day_dates)
                    errors.append(
                        f"{linux_path.name}: {row_label} {name}: "
                        f"Windows {windows_value:g}, Linux {linux_value:g}"
                    )

    if value_mismatches > 10:
        errors.append(
            f"{linux_path.name}: {value_mismatches - 10} additional "
            "daily value mismatches omitted"
        )
    return errors


def format_row_key(
    key: TimeSeriesKey, day_dates: Optional[dict[int, tuple[int, int, int]]]
) -> str:
    if isinstance(key, tuple):
        date = key
    elif isinstance(key, int) and day_dates is not None and key in day_dates:
        date = day_dates[key]
    else:
        return f"day {key}"
    return f"{date[0]:04d}-{date[1]:02d}-{date[2]:02d}"


def output_value_name(path: Path, key: TimeSeriesKey, column: int) -> str:
    if isinstance(key, tuple):
        return DAILY_PLOT_NAMES[column - 1]
    for suffix, names in WATERBODY_PLOT_NAMES.items():
        if path.name.endswith(suffix) and column <= len(names):
            return names[column - 1]
    return f"value {column}"


def compare_daily_outputs(
    windows_directory: Path, linux_directory: Path, relative_tolerance: float
) -> list[str]:
    windows_outputs = {path.name: path for path in windows_directory.glob("*.out")}
    linux_outputs = {path.name: path for path in linux_directory.glob("*.out")}
    errors = []

    if not windows_outputs:
        return ["Windows executable produced no daily .out files"]
    if windows_outputs.keys() != linux_outputs.keys():
        missing_linux = sorted(windows_outputs.keys() - linux_outputs.keys())
        missing_windows = sorted(linux_outputs.keys() - windows_outputs.keys())
        if missing_linux:
            errors.append(f"Linux run is missing daily outputs: {', '.join(missing_linux)}")
        if missing_windows:
            errors.append(
                f"Windows run is missing daily outputs: {', '.join(missing_windows)}"
            )

    day_dates_by_scenario = {}
    for filename, path in windows_outputs.items():
        if "_parent_" in filename:
            continue
        rows = read_time_series_rows(path)
        day_dates_by_scenario[path.stem] = {
            day: key
            for day, (key, _) in enumerate(rows, start=1)
            if isinstance(key, tuple)
        }

    for filename in sorted(windows_outputs.keys() & linux_outputs.keys()):
        day_dates = None
        if "_parent_" in filename:
            scenario_stem = filename.rsplit("_parent_", maxsplit=1)[0]
            day_dates = day_dates_by_scenario.get(scenario_stem)
        errors.extend(
            compare_daily_output(
                windows_outputs[filename],
                linux_outputs[filename],
                relative_tolerance,
                day_dates,
            )
        )
    return errors


def prepare_run(run_directory: Path, include_daily_series: bool) -> Path:
    run_directory.mkdir()
    shutil.copytree(TEST_DATA / "Scenarios", run_directory / "Scenarios")

    input_lines = (TEST_DATA / "PRZMVVWM.txt").read_text().splitlines()
    input_lines[1] = f"{run_directory}/"
    input_lines[3] = f"{run_directory / 'Scenarios'}/"
    if include_daily_series:
        plot_count_line = input_lines[EXTRA_PLOTS_LINE_INDEX]
        if plot_count_line.split(",", maxsplit=1)[0].strip() != "0":
            raise ValueError(
                "The test input's extra-plot count is not zero; "
                "update the daily-output test setup."
            )
        waterbody_output_line = input_lines[WATERBODY_OUTPUT_LINE_INDEX]
        if (
            waterbody_output_line.split(",", maxsplit=1)[0].strip().lower()
            not in {"false", ".false."}
        ):
            raise ValueError(
                "The test input's waterbody-output flag is not false; "
                "update the daily-output test setup."
            )
        input_lines[WATERBODY_OUTPUT_LINE_INDEX] = "True"
        input_lines[EXTRA_PLOTS_LINE_INDEX] = str(len(DAILY_PLOT_RECORDS))
        plot_records_index = EXTRA_PLOTS_LINE_INDEX + 1
        input_lines[plot_records_index:plot_records_index] = DAILY_PLOT_RECORDS

    input_lines = [
        line.replace(".\\Scenarios\\", "Scenarios/") for line in input_lines
    ]
    input_file = run_directory / "PRZMVVWM.txt"
    input_file.write_text("\n".join(input_lines) + "\n")
    return input_file


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Build PRZM-VVWM and compare its Linux output with the testing fixtures."
    )
    parser.add_argument(
        "--linux-executable",
        type=Path,
        metavar="EXE",
        help="test an existing Linux executable instead of building with ifx",
    )
    parser.add_argument(
        "--compare-windows-reference",
        action="store_true",
        help="also compare numerical results with the checked-in Windows reference outputs",
    )
    parser.add_argument(
        "--compare-daily-with-windows",
        type=Path,
        metavar="EXE",
        help="run a Windows executable through Wine and compare daily time-series output",
    )
    parser.add_argument(
        "--daily-relative-tolerance",
        type=float,
        default=1e-4,
        help="relative tolerance for daily values (default: 1e-4; absolute tolerance is zero)",
    )
    args = parser.parse_args()

    linux_executable = EXECUTABLE
    if args.linux_executable is not None:
        linux_executable = args.linux_executable.resolve()
        if not linux_executable.is_file():
            print(f"Linux executable not found: {linux_executable}", file=sys.stderr)
            return 2
    windows_executable = None
    if args.compare_daily_with_windows is not None:
        windows_executable = args.compare_daily_with_windows.resolve()
        if not windows_executable.is_file():
            print(f"Windows executable not found: {windows_executable}", file=sys.stderr)
            return 2
        if shutil.which("wine") is None:
            print("Wine is required for --compare-daily-with-windows.", file=sys.stderr)
            return 2
        if (
            not math.isfinite(args.daily_relative_tolerance)
            or args.daily_relative_tolerance < 0
        ):
            print(
                "--daily-relative-tolerance must be a finite non-negative number.",
                file=sys.stderr,
            )
            return 2

    if args.linux_executable is None:
        if EXECUTABLE.is_file():
            print(f"Using existing Linux executable: {EXECUTABLE}")
        else:
            subprocess.run([str(BUILD_SCRIPT)], cwd=ROOT, check=True)

    with tempfile.TemporaryDirectory(prefix="przm-vvwm-test-") as temporary_directory:
        temporary_root = Path(temporary_directory)
        linux_directory = temporary_root / "linux"
        input_file = prepare_run(
            linux_directory,
            include_daily_series=windows_executable is not None,
        )
        linux_result = subprocess.run(
            [str(linux_executable), str(input_file)],
            cwd=linux_directory,
            capture_output=True,
            text=True,
        )
        if linux_result.returncode:
            print(linux_result.stdout, end="", file=sys.stderr)
            print(linux_result.stderr, end="", file=sys.stderr)
            print(
                f"Linux PRZM-VVWM exited with status {linux_result.returncode}",
                file=sys.stderr,
            )
            return linux_result.returncode

        errors = []
        for expected_name, actual_name in EXPECTED_OUTPUTS.items():
            expected_path = TEST_DATA / expected_name
            actual_path = linux_directory / actual_name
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

        if windows_executable is not None:
            windows_directory = temporary_root / "windows"
            windows_input = prepare_run(windows_directory, include_daily_series=True)
            windows_result = subprocess.run(
                ["wine", str(windows_executable), str(windows_input)],
                cwd=windows_directory,
                capture_output=True,
                text=True,
            )
            if windows_result.returncode:
                print(windows_result.stdout, end="", file=sys.stderr)
                print(windows_result.stderr, end="", file=sys.stderr)
                print(
                    "Windows PRZM-VVWM exited with status "
                    f"{windows_result.returncode}",
                    file=sys.stderr,
                )
                return windows_result.returncode
            errors.extend(
                compare_daily_outputs(
                    windows_directory,
                    linux_directory,
                    args.daily_relative_tolerance,
                )
            )

        if errors:
            print("\n".join(errors), file=sys.stderr)
            print("Regression tests failed.", file=sys.stderr)
            return 1

    print(f"Linux smoke tests passed ({len(EXPECTED_OUTPUTS)} output files).")
    if windows_executable is not None:
        print("Daily time-series outputs matched the Windows executable.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
