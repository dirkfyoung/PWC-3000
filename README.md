# PWC-3000

This repository is based on the original [PWC-3000 repository](https://github.com/dirkfyoung/PWC-3000). It retains the PWC-3 application and adds a Linux build and release path for the PRZM-VVWM model.

## Changes from the original repository

- Added `PRZM-VVWM/build_gfortran.sh` to compile PRZM-VVWM with GNU Fortran (gfortran), without requiring the Visual Studio Fortran project.
- Made small Fortran source adjustments needed by the gfortran build: corrected a logical negation and removed incomplete `USE` statements.
- Added a GitHub Actions workflow that builds PRZM-VVWM and attaches the executable to a GitHub Release when a `v*` tag is pushed.

These changes add a build and distribution path for the model; they do not replace the existing Windows PWC-3 GUI or installer.

## Build PRZM-VVWM on Linux

Install gfortran, then run the build script from the repository root:

```sh
./PRZM-VVWM/build_gfortran.sh
```

By default, the executable statically links the GNU Fortran and GCC runtime libraries. To link those libraries dynamically instead, pass `--dynamic`:

```sh
./PRZM-VVWM/build_gfortran.sh --dynamic
```

The executable is written to `PRZM-VVWM/build/PRZM-VVWM`. Static runtime linking does not include system libraries such as glibc; check runtime dependencies with `ldd`. The build refuses stale `.mod` files under `PRZM-VVWM/source/`; generated module files belong in the ignored `build/` directory.

## Run the Linux regression tests

The runner requires Python 3 and gfortran. From the repository root, run:

```sh
python3 testing/run_linux_tests.py
```

The script builds PRZM-VVWM, copies `testing/PRZMVVWM.txt` and the `testing/Scenarios/` fixtures into a temporary directory, adjusts the Windows-style fixture paths for Linux, and runs the executable there. It removes the temporary directory when finished, leaving the checked-in fixtures unchanged.

By default, the build statically links the GNU Fortran and GCC runtimes. The test checks that the executable exits successfully and produces all six expected summary files with the expected run IDs and numeric-column structure. It does not compare the numerical values. A missing output, unexpected output structure, or unsuccessful executable run makes the script exit with an error.

To test the dynamically linked build instead:

```sh
python3 testing/run_linux_tests.py --dynamic
```

The checked-in summary values are references from the Windows Intel Fortran build. To explicitly compare Linux values with the Windows references, use:

```sh
python3 testing/run_linux_tests.py --compare-windows-reference
```

This optional comparison uses a relative tolerance of `1e-3` and an absolute tolerance of `1e-10`; it exits with an error when the values differ beyond those tolerances. The options can be combined to compare the dynamically linked build:

```sh
python3 testing/run_linux_tests.py --dynamic --compare-windows-reference
```

## Create a release

Push a version tag beginning with `v` (for example, `v1.0.0`) to trigger the release workflow. The workflow builds the executable and uploads it to the GitHub Release for that tag.
