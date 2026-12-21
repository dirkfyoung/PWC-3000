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

The executable is written to `PRZM-VVWM/build/PRZM-VVWM`.

## Create a release

Push a version tag beginning with `v` (for example, `v1.0.0`) to trigger the release workflow. The workflow builds the executable and uploads it to the GitHub Release for that tag.
