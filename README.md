# PWC-3000

This repository is based on the original [PWC-3000 repository](https://github.com/dirkfyoung/PWC-3000). It retains the PWC-3 application and adds a Linux build and release path for the PRZM-VVWM model.

## Changes from the original repository

- Added `PRZM-VVWM/build_ifx.sh` to compile PRZM-VVWM with Intel oneAPI Fortran on Linux, without requiring the Visual Studio Fortran project. The gfortran script remains available as an optional alternative.
- Made small Fortran source adjustments for Linux compiler compatibility: corrected a logical negation and removed incomplete `USE` statements.
- Updated the GitHub Actions release workflow to build with Intel oneAPI Fortran and attach the executable to a GitHub Release when a `v*` tag is pushed.

These changes add a build and distribution path for the model; they do not replace the existing Windows PWC-3 GUI or installer.

## Build PRZM-VVWM on Linux with Intel Fortran

Install Intel oneAPI Fortran using Intel's [official download page](https://www.intel.com/content/www/us/en/developer/tools/oneapi/fortran-compiler-download.html). On Ubuntu, after configuring Intel's APT repository as described there, install and build with:

```sh
sudo apt install intel-oneapi-compiler-fortran
source /opt/intel/oneapi/setvars.sh
./PRZM-VVWM/build_ifx.sh
```

The default build produces `PRZM-VVWM/build/PRZM-VVWM` with Intel's `precise` floating-point model. It uses the Windows project's 8-byte integer, 8-byte real, and 16-byte double-precision kinds, plus its 600-value heap-array setting. Intel runtime libraries are statically linked; system libraries such as glibc are still required.

To create a separate diagnostic build using Intel's `consistent` floating-point model, which disables FMA contraction and selects math functions intended to be consistent across microarchitectures of the same architecture, run:

```sh
./PRZM-VVWM/build_ifx.sh --fp-model consistent
python3 testing/run_linux_tests.py \
  --linux-executable PRZM-VVWM/build/PRZM-VVWM-consistent \
  --compare-daily-with-windows CommonOutput/PRZM-VVWM.exe
```

This mode tests compiler-side floating-point variation; it does not reproduce the Windows runtime or guarantee parity.

An optional gfortran build remains available with `./PRZM-VVWM/build_gfortran.sh`; it is not used by the release workflow.

Both build scripts refuse stale `.mod` files under `PRZM-VVWM/source/`; generated module files belong in the ignored `build/` directory.

## Run the Linux regression tests

The runner reuses `PRZM-VVWM/build/PRZM-VVWM` if it already exists; it builds with `ifx` only when that executable is missing. If a build is needed, initialize oneAPI in each new terminal first. If the runner reports `ifx was not found on PATH`, source the environment in the current shell:

```sh
source /opt/intel/oneapi/setvars.sh
ifx --version
```

From the repository root, run the fixture smoke test:

```sh
python3 testing/run_linux_tests.py
```

The script copies `testing/PRZMVVWM.txt` and the `testing/Scenarios/` fixtures into a temporary directory, adjusts the Windows-style fixture paths for Linux, and runs the executable there. It removes the temporary directory when finished, leaving the checked-in fixtures unchanged. Since an existing executable is reused without checking source timestamps, remove it to force a rebuild after changing source:

```sh
rm PRZM-VVWM/build/PRZM-VVWM
```

The test checks that the executable exits successfully and produces all six expected summary files with the expected run IDs and numeric-column structure. It does not compare numerical values. A missing output, unexpected output structure, or unsuccessful executable run makes the script exit with an error.

The checked-in summary values are references from the Windows Intel Fortran build. To explicitly compare Linux values with the Windows references, use:

```sh
source /opt/intel/oneapi/setvars.sh
python3 testing/run_linux_tests.py --compare-windows-reference
```

This optional comparison uses a relative tolerance of `1e-3` and an absolute tolerance of `1e-10`; it exits with an error when the values differ beyond those tolerances.

To compare daily values directly with the Windows executable, install Wine and run:

```sh
python3 testing/run_linux_tests.py \
  --compare-daily-with-windows CommonOutput/PRZM-VVWM.exe
```

This opt-in test runs both executables in separate temporary directories and compares dated field time-series rows for runoff, erosion, top-node water content, infiltration, top-node concentration, and chemical runoff/erosion fluxes into VVWM. It also enables and compares the daily pond, WPEZ, and TPEZ output files. Comparisons use a relative tolerance of `1e-4` and zero absolute tolerance; adjust the relative tolerance with `--daily-relative-tolerance`. The regular Linux test does not require Wine.

To run the same fixture and daily comparison using an already-built Linux executable, pass `--linux-executable`; this skips the ifx build:

```sh
python3 testing/run_linux_tests.py \
  --linux-executable PRZM-VVWM/build/PRZM-VVWM \
  --compare-daily-with-windows CommonOutput/PRZM-VVWM.exe
```

## Current Linux/Windows numerical differences

The differences are concentrated in Pond/WPEZ outputs:

- The checked-in summary comparison's mean absolute percentage difference is 0.0038% for Pond and 0.0413% for WPEZ; TPEZ summary values match.
- In the daily executable comparison, the logged field series—including chemical runoff and erosion fluxes—match at their printed precision. TPEZ daily output also matches at printed precision.
- Pond and WPEZ daily outputs differ. The first reported Hay differences are on 1961-11-21 (for example, pond water concentration is `9.856e-6` in Windows and `9.8687e-6` in Linux). Corn differences begin on 1962-01-17; smaller WPEZ depth differences also appear for Cotton.

### Numerical comparison results

Results below are from the Intel ifx 2026.3 `precise` Linux executable compared with the checked-in Windows references and `CommonOutput/PRZM-VVWM.exe`.

Mean absolute percentage difference is the average of `abs((Linux - Windows) / Windows * 100)` over all compared numeric values; equal zero values contribute 0%. Individual examples below show the signed percentage difference. Daily pairs containing non-finite values are excluded from the average; Hay WPEZ includes 291 pairs where only one executable produced `NaN`. Percentages are approximate because the source outputs are rounded.

`--compare-windows-reference` compares the six checked-in summary and median files using relative tolerance `1e-3` and absolute tolerance `1e-10`:

| Reference files | Windows reference → Linux value (signed % difference) | Mean absolute % difference |
|---|---|---:|
| `test_summary.txt`, `test_medians_Pond.txt` | Hay Pond `B 1-day`: `936.54 → 937.86` (+0.1409%); median `936.5 → 937.9` (+0.1495%) | 0.0038% |
| `test_summary_WPEZ.txt`, `test_medians_wpez.txt` | Hay WPEZ `1-d avg`: `739.75 → 741.57` (+0.2460%); `4-d avg`: `570.67 → 578.95` (+1.4509%); `B 1-day`: `556.51 → 557.29` (+0.1402%). Corresponding medians: `739.8 → 741.6` (+0.2433%), `570.7 → 579.0` (+1.4544%), `556.5 → 557.3` (+0.1438%) | 0.0413% |
| `test_summary_tpez.txt`, `test_medians_tpez.txt` | Values match | 0.0000% |

`--compare-daily-with-windows` compares daily values using relative tolerance `1e-4` and absolute tolerance `0`:

| Scenario/output | Mean absolute % difference | Example (Windows → Linux; signed % difference) |
|---|---:|---|
| Corn Pond | 0.0018% | 1962-01-17 water concentration: `1.1068e-4 → 1.1079e-4` (+0.0994%) |
| Corn WPEZ | 0.0046% | 1962-01-17 water concentration: `4.0509e-5 → 3.9891e-5` (-1.5256%) |
| Hay Pond | 0.0177% | 1961-11-21 water concentration: `9.856e-6 → 9.8687e-6` (+0.1289%) |
| Hay WPEZ | 0.2373% | 1961-11-21 water concentration: `1.0127e-5 → 1.0039e-5` (-0.8690%) |
| Cotton Pond | 0.00000048% | No mismatch at the `1e-4` relative tolerance |
| Cotton WPEZ | 0.00000075% | No mismatch at the `1e-4` relative tolerance |
| Field time series and TPEZ | 0.0000% | Values match at printed precision |

The daily files have limited printed precision, so these averages do not rule out smaller internal differences.

### Fortran source differences from `origin/master`

The Fortran source diff consists of:

- `PRZM-VVWM/source/ReadInputs.f90`: changes `not(is_app_window(i))` to the standard `.not. is_app_window(i)` logical-negation syntax. Its intended Boolean operation is unchanged.
- `PRZM-VVWM/source/TPEZ-WPEZ.f90`, `PRZM-VVWM/source/vvwm/MassInputs.f90`, and `PRZM-VVWM/source/vvwm/VVWM.f90`: removes empty `use nonInputVariables, only:` statements. They import no names and contain no executable logic.
- `PRZM-VVWM/source/TPEZ-WPEZ.f90`, `MainLoopTPEZ`: changes the unconditional `degradateProduced1 = 0.` assignment to run only when `nchem > chem_index`. This avoids resetting the degradate array when there is no downstream chemical; in the one-chemical fixture, that array is not allocated.

To test the only behavior-changing diff, a temporary ifx build restored the unconditional reset from `origin/master`. With the test fixture (`nchem=1`), all numeric values in the 12 daily `.out` files matched the guarded build at printed precision. This indicates the source changes do not cause the observed fixture Pond/WPEZ differences at the precision tested; it does not prove equivalence for all inputs or below the files' output precision.

Using Intel Fortran on Linux makes a GNU-versus-Intel compiler-family difference an unlikely sole explanation, but matching field values at printed precision does not prove that the internal values passed to VVWM are bit-identical. The Linux build uses Intel ifx 2026.3, and the Windows project is configured for ifx with the same integer, real, double-precision, and heap-array settings. However, the checked-in Windows executable contains an Intel Fortran runtime message catalog marked `V20.0-001 Jan 10 2019`. That suggests an older runtime; the executable's exact compiler version and build options are not confirmed. The Windows Release project also does not record an explicit floating-point model, while the Linux script requests `-fp-model precise`.

Bounds-checked and Valgrind Memcheck runs completed the test fixture without bounds, allocation, or uninitialized-read errors. This covers the exercised fixture paths, not every possible input. A separate floating-point trap found a zero-count division in the post-breakthrough groundwater statistic; that edge case is not evidence of memory corruption and has not been shown to cause the Pond/WPEZ differences.

The remaining plausible causes are:

- **Compiler version and build settings:** Intel is now used on both platforms, but the Windows executable's runtime marker and unrecorded compiler options mean this is not yet a controlled same-version, same-flags comparison.
- **Platform math/runtime behavior:** Windows and Linux use different operating-system runtimes and Intel math-library builds. Floating-point environment, CPU instructions, and rounding behavior can also differ even with the same compiler version.
- **Sensitivity in the VVWM solver:** the unchanged two-compartment analytical calculation in `CoreCalculations.F90` computes a discriminant and roots using subtractive expressions (including `sqrt(af*af-dif)` and `(af-bbb)/2.`), then divides by those roots and related coefficients. If a case is ill-conditioned, small input or math-library differences could grow into visible Pond/WPEZ differences. This is a plausible mechanism, not a confirmed cause.
- **Small upstream inputs not visible in output:** field values match only at the files' printed precision, so smaller differences at the field-to-VVWM handoff remain possible. No OS-specific preprocessor branches were found in the checked-in source.

The best next discriminator is to rebuild the Windows executable from the same source revision with the same ifx version and equivalent optimization, floating-point, and kind-size options. Then capture full-precision values at the field-to-VVWM handoff and at the first differing waterbody solver step. If parity remains different under a controlled build, compare the platforms' floating-point environment and math runtimes before changing the solver. The daily comparison currently exits nonzero when differences exceed its tolerance; do not relax it just to make the comparison pass.

The Intel oneAPI Fortran 2026.3 Linux build passes the six-output fixture smoke test. Its daily comparison also shows Pond/WPEZ differences from the Windows executable, beginning on 1961-11-21 for Hay and 1962-01-17 for Corn; the logged field series and TPEZ output match at printed precision. Using Intel Fortran on Linux therefore does not eliminate the observed waterbody differences.

The optional `--fp-model consistent` build was also tested against the default `precise` build. All 12 daily `.out` files had identical numeric values at printed precision. Against Windows, both Linux builds reported the same first Pond/WPEZ mismatches and the same per-file mismatch counts. This makes FMA contraction and the compiler's microarchitecture-specific math selection unlikely to be the sole cause of the printed differences; it does not rule out smaller internal differences or the different Windows/Linux runtime builds.

## Create a release

Push a version tag beginning with `v` (for example, `v1.0.0`) to trigger the release workflow. The workflow builds the executable and uploads it to the GitHub Release for that tag.

If that tag already has a GitHub Release, rerunning the workflow replaces its `PRZM-VVWM` executable asset instead of trying to create a duplicate release.

To rebuild an existing tag without moving it, use **Actions → Release PRZM-VVWM → Run workflow**, select the default branch, and enter the tag (for example, `v0.9.2`). The manual run checks out that tag's source and updates its existing release asset.
