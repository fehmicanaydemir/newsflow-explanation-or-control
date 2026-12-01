# NewsFlow — Reproducibility Repository

This repository accompanies the paper *"Is it Explanation or Control? An Experimental Study of Counterfactual Explanations and User Control in News Recommender Systems"* by Fehmican Aydemir, Jasmin Kareem, and Martijn C. Willemsen (ACM IUI '27). It contains the study interfaces, backend code, and analysis scripts for both the pilot study and the main study, along with aggregate result tables and console logs confirming that the analysis code reproduces the numbers reported in the paper.

## What's included

- **`pilot/`**, **`main_study/`** — the study web application (frontend + backend) for each study, including the scripts that generate article embeddings
- **`analysis/`** — R scripts implementing the reported statistical analyses
- **`results/`** — aggregate/summary output tables and console logs from running the analysis scripts, provided so readers can verify reported numbers without needing raw data

## What's NOT included, and why

Raw participant-level data is not included in this repository, in line with participant privacy commitments made during data collection (GDPR). This repository provides:
1. The complete analysis code used to process that data
2. Aggregate, non-identifying output (condition-level means, model fit statistics, reliability coefficients, etc.) confirming the code produces the reported results

All analysis scripts were verified to run end-to-end against the actual study data prior to this repository's creation; the `results/*/console_logs/` folders contain the real console output from those runs.

## External datasets

The article embedding scripts need two public news datasets, which are not redistributed here. The pilot study uses MIND and the main study uses IDEA. Place them in a `data/` folder in the repository root:

| Study | Dataset | Used by | Expected path | Source |
|---|---|---|---|---|
| Pilot | MIND-small (training split) | `pilot/generate_embeddings_384.py` | `data/MINDsmall_train/news.tsv` | https://msnews.github.io/ |
| Main | IDEA article file | `main_study/generate_embeddings_384_idea.py` | `data/IDEA/articles.json` | Informfully datasets: https://github.com/Informfully/Datasets |

Adjust the path constants at the top of each script if you store the files elsewhere.

## Pilot Study

| Script | Purpose | Corresponds to |
|---|---|---|
| `analysis/pilot/01_data_preparation.R` | Loads raw event logs, parses survey responses, scores composite constructs, applies exclusion criteria | Section 4.1 (Recruitment, N=70) |
| `analysis/pilot/02_anova_pairwise_comparisons.R` | One-way ANOVA, Shapiro-Wilk/Levene assumption checks, Tukey HSD post-hoc, Benjamini-Hochberg FDR correction, 2×2 factorial ANOVA | Section 4.2 (Randomization Check, Manipulation Checks, Main Analyses); Tables 2, 3, 4 |

## Main Study

| Script | Purpose | Corresponds to |
|---|---|---|
| `analysis/main_study/01_data_preparation.R` | Loads raw event logs, parses survey responses, scores composite constructs (N=258) | Section 5.1.6 (Recruitment) |
| `analysis/main_study/02_descriptives_reliability.R` | Demographics, randomization balance checks, reliability (Cronbach's α), AVE, convergent/discriminant validity, MC1/MC2 self-report vs. behavioral validation, WHY-E/WHY-C branching-reason analysis | Section 5.2.1–5.2.2 (Preliminary Analyses) |
| `analysis/main_study/04_structural_model.R` | Final structural equation model (WLSMV), plus two reported robustness checks (direct Agency paths; Control × Warm-up moderation) | Section 5.2.3 (Structural Model); Appendix (robustness checks) |
| `analysis/main_study/04b_sem_time_on_task.R` | Structural model re-estimated in time-restricted subsamples (task time and reading-time thresholds) | Time on Task section; Appendix, Table `tab:time` |
| `analysis/main_study/05_time_on_task.R` | Time-on-task sensitivity analyses (median and fixed thresholds) | Time on Task section |
| `analysis/main_study/09_time_decomposition.R` | Decomposition of task time from the raw event logs (requires raw data) | Time on Task appendix |
| `analysis/main_study/15_time_engagement_robustness.R` | Median-split comparisons of behavior and ratings, continuous moderation by task time, and explanation use (requires raw data) | Time on Task section; Appendix, Tables `app-time-*` |
| `analysis/main_study/mplus/` | Mplus input/output for the reported EFA and CFA | Appendix (EFA/CFA) |

## Running the pipeline

Each R script auto-detects its data location via a relative path, or (for `02_anova_pairwise_comparisons.R`) via project-root auto-detection. To reproduce the analysis from raw data:

1. Place the raw event-log CSV in `raw_data/` (not included in this repo — see Contact below for access)
2. Run scripts in numerical order within each study's `analysis/` subfolder
3. Output will be written to `output/` (gitignored)

## Key methodological notes

- **A2 item exclusion**: The Agency construct's fourth item (A2) was included in the pilot study (4-item scale) but excluded from the main study's Agency composite (3-item scale) following EFA evidence of a cross-loading (see `analysis/main_study/mplus/EFA.inp`/`efa.out`). This is a deliberate, evidence-based difference between the two studies, not an inconsistency.
- **Personalisation exclusion from the SEM**: Personalisation was measured in both studies but excluded from the main study's structural model due to high inter-factor correlations with Satisfaction and Trust in the CFA (see `analysis/main_study/mplus/CFA.inp`/`cfa.out`).
- **Pilot-to-main-study changes**: Several methodological refinements were made between the pilot and main study based on pilot findings, including counterfactual explanation profile normalization, a branching reason-item (WHY-C) to disambiguate non-use from non-comprehension of the removal feature, and server-side condition-assignment balancing. These are documented in the paper's methods sections.


## Citation

This repository contains the code and materials for the recently accepted paper:

> **Is it Explanation or Control? An Experimental Study of Counterfactual Explanations and User Control in News Recommender Systems**  
> Fehmican Aydemir, Jasmin Kareem, and Martijn C. Willemsen, 
> Proceedings of the 32nd International Conference on Intelligent User Interfaces (IUI '27)*, 2027,
> [Paper](to be published soon)

If you use this code or build on this work, please cite the following. Note that the proceedings are not published yet:

```bibtex
@inproceedings{Aydemir2027Is,
  author    = {Aydemir, Fehmican and Kareem, Jasmin and Willemsen, Martijn},
  title     = {Is it Explanation or Control? An Experimental Study of Counterfactual Explanations and User Control in News Recommender Systems},
  booktitle = {Proceedings of the 32nd International Conference on Intelligent User Interfaces},
  series    = {IUI '27},
  year      = {2027},
  pages     = {XXX},
  publisher = {Association for Computing Machinery},
  address   = {XXX},
  doi       = {10.1145/XXXXXXX.XXXXXXX},
  url       = {https://doi.org/10.1145/XXXXXXX.XXXXXXX}
}
```

## Contact

Questions about this repository, or requests for raw-data access for replication or other research purposes (which may require a data-sharing agreement), can be directed to Jasmin Kareem (j.kareem@tue.nl, corresponding author) or Fehmican Aydemir (f.aydemir@student.tue.nl).
