#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"

if ! command -v gfortran >/dev/null 2>&1; then
    echo "ERROR: gfortran was not found on PATH." >&2
    exit 1
fi

mkdir -p build

gfortran -fdefault-integer-8 -fdefault-real-8 -ffree-line-length-none \
    -Jbuild -Ibuild -o build/PRZM-VVWM \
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

echo "Build succeeded: build/PRZM-VVWM"
