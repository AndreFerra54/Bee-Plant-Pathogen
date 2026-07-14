# Bee-Plant-Pathogen

This repository contains the R script and dataset used to analyse bee communities, plant–pollinator interaction networks, and pathogen prevalence across wild and managed bees.

---

## Associated publication

**Title:** *Unshared on the top: strong segregation of pathogen communities between western honey bees and wild bees in a retreating glacier foreland*

**Authors:** *Andrea Ferrari, Giovanni Cilia, Matteo Conti, Bao Ngan Tu, Nora Khelidj, Gianalberto Losapio, Carlo Polidori*

**Journal:** *Oikos*

**Year:** *2026*

**DOI:** *Article being published*

**Dryad:** *https://doi.org/10.5061/dryad.sqv9s4nkh*

---

## Necessary files to run the analyses

* `Script.R` → Main script for the full analysis pipeline
* `Dataset_Ferpecle.xlsx` → Dataset containing both analytical data and metadata sheets

**Important:** `Script.R` and `Dataset_Ferpecle.xlsx` must be placed in the **same directory**.

When the script is run, the following folders will be automatically created:

* `results/` → Statistical outputs, interaction matrices, and model summaries
* `figures/` → Graphical outputs and publication-ready figures

---

## Workflow overview

1. Download the repository files
2. Place `Script.R` and `Dataset_Ferpecle.xlsx` in the same folder
3. Open the script in RStudio
4. Run the script sequentially following the section numbering

The analysis pipeline is divided into modular sections:

## Script structure

* **0 – Prepare the environment** → Installs and loads required packages, creates output directories, imports the dataset and metadata, formats variables, and prepares the R environment.

* **1 – Bee community statistics** → Generates abundance tables for bee genera and species and produces community composition plots.

* **2 – Network analyses** → Builds plant–pollinator interaction matrices, generates bipartite network visualizations, calculates specialization and network metrics (H2, connectance, niche overlap, weighted NODF, d′), and identifies interaction modules.

* **3 – Pathogen analyses** → Evaluates pathogen prevalence and pathogen loads across bee taxa and habitat stages using linear models and generalized linear mixed models. Analyses include DWV, ABPV, CBPV, *Nosema ceranae*, and *Lotmaria passim*.

* **4 – Ecological plots** → Produces publication-ready figures showing pathogen loads, pathogen prevalence, floral richness, and bee richness across habitat stages.

---

## Main outputs

### Results

* Interaction matrices
* Network metrics and specialization indices
* Model outputs and ANOVA tables
* Post-hoc pairwise comparisons

### Figures

* Bee genus abundance plots
* Bee species abundance plots
* Plant–pollinator network diagrams
* Network modularity plots
* Pathogen abundance plots
* Floral richness plots
* Bee richness plots

---

## Requirements

The script automatically installs missing packages.

**R version > 3.4** should be sufficient, although more recent versions are recommended.

---

## Contact

For questions regarding the analyses, data, or code:

**Andrea Ferrari**
*[a.ferrari.research@gmail.com](mailto:a.ferrari.research@gmail.com)*

---

## Citation

If you use this code or dataset, please cite the associated publication once available.
