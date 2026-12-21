#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"

fp_model=precise
output=build/PRZM-VVWM
if (( $# > 0 )); then
    if [[ $# != 2 || $1 != --fp-model ]]; then
        echo "Usage: $0 [--fp-model precise|consistent]" >&2
        exit 2
    fi
    case "$2" in
        precise)
            ;;
        consistent)
            fp_model=consistent
            output=build/PRZM-VVWM-consistent
            ;;
        *)
            echo "Usage: $0 [--fp-model precise|consistent]" >&2
            exit 2
            ;;
    esac
fi

stale_module=$(find source -type f -name '*.mod' -print -quit)
if [[ -n "$stale_module" ]]; then
    echo "ERROR: Remove stale Fortran module file '$stale_module' before building." >&2
    exit 1
fi

if ! command -v ifx >/dev/null 2>&1; then
    echo "ERROR: ifx was not found on PATH. Source /opt/intel/oneapi/setvars.sh first." >&2
    exit 1
fi

mkdir -p build

ifx -O2 -heap-arrays 600 -fp-model "$fp_model" -static-intel \
    -integer-size 64 -real-size 64 -double-size 128 \
    -module build -I build -o "$output" \
    source/ConstantsVariables2020.f90 \
    source/SprayDepositionCurves.f90 \
    source/vvwm/WaterBodyParameters.f90 \
    source/TPEZ_spray_Initialization.f90 \
    source/Allocations.f90 \
    source/clock_variables.f90 \
    source/vvwm/Utilities.F90 \
    source/Utilities_1.f90 \
    source/Erosion2020.f90 \
    source/Curve_Number_Table.f90 \
    source/Output_from_Field.f90 \
    source/Plant_Pesticide_Processes.f90 \
    source/volatilization.f90 \
    source/Temperature_Calcs.f90 \
    source/field_hydrology.f90 \
    source/NonidealSorption.f90 \
    source/Pesticide_Application.f90 \
    source/ReadInputs.f90 \
    source/Chemica_Transport.f90 \
    source/Initialization.f90 \
    source/PRZM_Version.f90 \
    source/PlantGrowth.f90 \
    source/ProcessMedians.f90 \
    source/SchemeLoad.f90 \
    source/vvwm/CoreCalculations.F90 \
    source/vvwm/degradation.F90 \
    source/vvwm/omega_mass_xfer.f90 \
    source/vvwm/MassInputs.f90 \
    source/vvwm/ProcessMetffiles.f90 \
    source/vvwm/solute_holding_capacity.f90 \
    source/vvwm/VolumeAndWashout.f90 \
    source/TPEZ-WPEZ.f90 \
    source/vvwm/outputprocessing.f90 \
    source/vvwm/VVWM.f90 \
    source/Start.f90

echo "Build succeeded: $output"
