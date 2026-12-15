"""
Shared configuration for all replication_civ flows.

Edit the settings below to match your HPC cluster, then run:
  > scriptflow run check       # verify container image + required inputs
  > scriptflow run all         # from project root (runs everything)
  > scriptflow run judge       # or run individually
  > scriptflow run sim_mk
  > scriptflow run sim_approx
"""

import os

# ==============================================================================
# Slurm settings - EDIT THESE for your cluster
# ==============================================================================

SLURM_ACCOUNT   = "faculty"             # Slurm account
SLURM_USER      = "wiemann"             # Slurm username
SLURM_PARTITION = "standard"            # Slurm partition
SLURM_MODULES   = ""                    # module load string if apptainer needs to be loaded
SLURM_WALLTIME  = "0-04:00:00"          # Default wall time (d-hh:mm:ss)
SLURM_MAXSIZE   = 120                   # Max concurrent Slurm jobs

# ==============================================================================
# Data and container paths - EDIT THESE for your filesystem
# ==============================================================================

PROJECT_ROOT    = os.path.dirname(os.path.abspath(__file__))

# Directory holding clean_Miami_data.dta (from https://www.openicpsr.org/openicpsr/project/209883/version/V1/view).
DATA_ROOT       = os.path.join(PROJECT_ROOT, "data")
JUDGE_DATA_ROOT = os.path.join(DATA_ROOT, "judge")

# Where the provided Apptainer image is stored
CONTAINER_DIR   = os.path.join(PROJECT_ROOT, "containers")
APPTAINER_IMAGE = os.path.join(CONTAINER_DIR, "replication_civ.sif")
