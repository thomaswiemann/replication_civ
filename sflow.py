"""
Master scriptflow for the Optimal Categorical Instrumental Variables replication package.

Runs all three pipelines from the project root:
  1. Miami-Dade bail judges application (Section 5 & Appendix H)
  2. MK Monte Carlo simulation (Section 4 & Appendix F)
  3. Three-point uniqueness Monte Carlo simulation (Appendix G)

Before running, edit config.py with your cluster settings, then:
  > scriptflow run check        # verify container image + required inputs
  > scriptflow run all          # run everything
  > scriptflow run judge        # run only the Miami-Dade judges application
  > scriptflow run sim_mk       # run only the MK simulation
  > scriptflow run sim_approx   # run only the uniqueness simulation
"""

import os
import sys

import scriptflow as sf

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from config import *

# ==============================================================================
# Host - Slurm scheduler settings
# ==============================================================================

sf.init({
    "executors": {
        "slurm": {
            "maxsize":   SLURM_MAXSIZE,
            "account":   SLURM_ACCOUNT,
            "user":      SLURM_USER,
            "partition": SLURM_PARTITION,
            "modules":   SLURM_MODULES,
            "walltime":  SLURM_WALLTIME,
        }
    },
    "debug": False,
})

# ==============================================================================
# Containers - declared per task
# ==============================================================================

MAIN_CONTAINER = sf.ContainerSpec(
    image   = APPTAINER_IMAGE,
    binds   = [f"{PROJECT_ROOT}:{PROJECT_ROOT}", f"{DATA_ROOT}:{DATA_ROOT}"],
    flags   = ["--cleanenv", "--no-home"],
    workdir = PROJECT_ROOT,
)

# ==============================================================================
# Application parameters
# ==============================================================================

NSIM_PER_JOB = 100
SEED_VEC     = [1729, 1829, 1929, 2029, 2129, 2229, 2329, 2429, 2529, 2629]

# --- MK simulation ---
MK_HETERO      = [0, 1]
MK_TABLE_NOBS  = [800, 1000, 4000, 6000]
MK_TABLE_K0    = [2, 4, 20]
MK_FIGURE_NOBS = [800, 1000]
MK_FIGURE_K0   = 2
MK_FIGURE_TAU  = [
    -0.4, -0.35, -0.3, -0.25, -0.2, -0.15, -0.1, -0.075, -0.05, -0.025,
     0.025,  0.05,  0.075,  0.1,  0.15,  0.2,  0.25,  0.3,  0.35,  0.4,
]
MK_CELLS = (
    [(h, n, 0, K0) for h in MK_HETERO for n in MK_TABLE_NOBS for K0 in MK_TABLE_K0]
    + [(h, n, tau, MK_FIGURE_K0) for h in MK_HETERO for n in MK_FIGURE_NOBS for tau in MK_FIGURE_TAU]
)

# --- Three-point uniqueness simulation ---
APPROX_HETERO = [0, 1]
APPROX_NOBS   = [1200, 7200]

# ==============================================================================
# Main flows
# ==============================================================================


async def flow_check():
    """Verify container image and required inputs are present (runs on host)."""
    await sf.Task(
        cmd  = "python3 preflight.py",
        name = "check",
    ).set_retry(0).set_cpu(1).set_memory(2)


async def flow_all():
    """Run all three replication pipelines sequentially."""
    await flow_judge()
    await flow_sim_mk()
    await flow_sim_approx()


# ==============================================================================
# Miami-Dade judges flows
# ==============================================================================


async def flow_judge():
    await flow_judge_est()
    await flow_judge_results()


async def flow_judge_est():
    await sf.Task(
        cmd       = f"Rscript --vanilla judge/run.R {JUDGE_DATA_ROOT} results/judge",
        outputs   = [
            "results/judge/summary.csv",
            "results/judge/leniency.csv",
            "results/judge/ncases.csv",
            "results/judge/ncases_FE.csv",
        ],
        name      = "judge_est",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(8)


async def flow_judge_results():
    task_tables = sf.Task(
        cmd       = "Rscript --vanilla judge/table.R",
        outputs   = "output/_tables/empirical/judge_res.tex",
        name      = "judge_tables",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)

    task_figures = sf.Task(
        cmd       = "Rscript --vanilla judge/plot.R",
        outputs   = [
            f"output/_images/judge/{f}.pdf"
            for f in ("hist_ncases", "hist_lb30_ub500", "hist_ncases_FE")
        ],
        name      = "judge_figures",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)

    await sf.bag(task_tables, task_figures)


# ==============================================================================
# MK simulation flows
# ==============================================================================


async def flow_sim_mk():
    await flow_sim_mk_sim()
    await flow_sim_mk_results()


async def flow_sim_mk_sim():
    tasks = [
        sf.Task(
            cmd       = f"Rscript --vanilla sim_MK/run.R {h} {NSIM_PER_JOB} {n} {tau} {K0} {seed} results/sim_MK/temp/h{h}_n{n}_tau{tau}_K{K0}_s{seed}",
            outputs   = f"results/sim_MK/temp/h{h}_n{n}_tau{tau}_K{K0}_s{seed}/replications.csv",
            name      = f"mk_h{h}_n{n}_tau{tau}_K{K0}_s{seed}",
            container = MAIN_CONTAINER,
        ).set_retry(0).set_cpu(1).set_memory(2)
        for h, n, tau, K0 in MK_CELLS
        for seed in SEED_VEC
    ]
    await sf.bag(*tasks)

    await sf.Task(
        cmd       = "Rscript --vanilla sim_MK/aggregate.R",
        outputs   = "results/sim_MK/summary.csv",
        name      = "sim_mk_aggregate",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)


async def flow_sim_mk_results():
    task_tables = sf.Task(
        cmd       = "Rscript --vanilla sim_MK/table.R",
        outputs   = [
            f"output/_tables/simulations/sim_resK{K0}{s}.tex"
            for K0 in MK_TABLE_K0
            for s in ("", "_constant")
        ],
        name      = "sim_mk_tables",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)

    task_figures = sf.Task(
        cmd       = f"Rscript --vanilla sim_MK/plot.R {MK_FIGURE_K0}",
        outputs   = [
            f"output/_images/simMK_wjive/simMK_hetero{h}_nobs{n}_K{MK_FIGURE_K0}{s}.pdf"
            for h in MK_HETERO
            for n in MK_FIGURE_NOBS
            for s in ("", "app")
        ] + [
            "output/_images/simMK_wjive/new_simMK_wjive-cropped.pdf",
            "output/_images/simMK_wjive/new_simMK_wjive_app-cropped.pdf",
        ],
        name      = "sim_mk_figures",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)

    await sf.bag(task_tables, task_figures)


# ==============================================================================
# Three-point uniqueness simulation flows
# ==============================================================================


async def flow_sim_approx():
    await flow_sim_approx_sim()
    await flow_sim_approx_results()


async def flow_sim_approx_sim():
    tasks = [
        sf.Task(
            cmd       = f"Rscript --vanilla sim_approx/run.R {d} {h} {NSIM_PER_JOB} {n} {seed} results/sim_approx/temp/d{d}_h{h}_n{n}_s{seed}",
            outputs   = f"results/sim_approx/temp/d{d}_h{h}_n{n}_s{seed}/replications.csv",
            name      = f"approx_d{d}_h{h}_n{n}_s{seed}",
            container = MAIN_CONTAINER,
        ).set_retry(0).set_cpu(1).set_memory(2)
        for d in range(1, 7)
        for h in APPROX_HETERO
        for n in APPROX_NOBS
        for seed in SEED_VEC
    ]
    await sf.bag(*tasks)

    await sf.Task(
        cmd       = "Rscript --vanilla sim_approx/aggregate.R",
        outputs   = "results/sim_approx/summary.csv",
        name      = "sim_approx_aggregate",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)


async def flow_sim_approx_results():
    await sf.Task(
        cmd       = "Rscript --vanilla sim_approx/plot.R",
        outputs   = [
            f"output/_images/simApprox/simApprox_hetero{h}_nobs{n}.pdf"
            for h in APPROX_HETERO
            for n in APPROX_NOBS
        ] + [
            "output/_images/simApprox/simApprox-legend.pdf",
        ],
        name      = "sim_approx_figures",
        container = MAIN_CONTAINER,
    ).set_retry(0).set_cpu(1).set_memory(4)
