# Ex-Ante IOp Analysis with Shapley Decomposition - PNAD 2014

Comprehensive analysis of Inequality of Opportunity (IOp) in Brazil using tree-based methods and Shapley value decomposition on PNAD 2014 microdata.

## Features

- **Ex-Ante IOp Analysis**: Conditional Inference Trees + Conditional Forests
- **Shapley Decomposition**: Component-wise contribution of circumstances to inequality
- **Regional Analysis**: State-level IOp breakdown
- **Automated Pipeline**: Download data, prepare, analyze, visualize

## Quick Start

### First Time Setup (automatic)

```r
# Run guided setup - installs packages and downloads data
source("00_init.R")
```

### First Time Setup (manual)

```r
# 1. Install dependencies
source("setup_packages.R")

# 2. Download PNAD 2014 data from IBGE (~500MB, 5-10 min)
source("download_data.R")
```

### Rodar análise (menu interativo)

```r
# Executa o pipeline e abre menu: 1=Ex-ante, 2=Shapley, 3=Ambos
source("run_analysis.R")
```

**Dica**: Para testes rápidos de Shapley, defina `SHAPLEY_NTREES <- 2` em `config.R` antes de rodar.

## Scripts

| Script | Purpose |
|--------|---------|
| `00_init.R` | Guided setup (packages + data download) |
| `setup_packages.R` | Install required R packages (including Shapley dependencies) |
| `download_data.R` | Download PNAD 2014 from IBGE, prepare data |
| `run_analysis.R` | Execute full analysis pipeline with optional Shapley |
| `config.R` | Configuration parameters |

## Project Structure

```
├── models/                    # Analysis functions
│   ├── data_preparation.R     # Data loading & cleaning
│   ├── functions_exante.R     # CTree & CForest methods
│   ├── functions_expost.R     # Transformation tree functions
│   └── functions_shapley.R    # Shapley decomposition
├── controllers/               # Analysis workflows
│   ├── exante_analysis.R      # Ex-ante IOp pipeline
│   ├── regional_analysis.R    # Regional (state-level) analysis
│   └── shapley_analysis.R     # Shapley decomposition controller
├── views/                     # Visualizations & reports
│   ├── generate_reports.R     # Ex-ante visualizations
│   ├── additional_analysis.R  # Supplementary analysis
│   └── shapley_visualization.R # Shapley plots & reports
├── data/                      # Input data
│   └── PNAD2014.RDS          # Auto-created by download_data.R
├── outputs/                   # Results (auto-created)
├── config.R                   # Configuration
├── setup_packages.R           # Install packages
├── download_data.R            # Download PNAD data
└── run_analysis.R             # Run analysis
```

## Output Files

### Ex-Ante Analysis (always created)

Results in `outputs/`:
- `iop_results.csv` - Ex-ante IOp metrics (Gini, MLD) by method
- `regional_iop_results.csv` - Regional breakdown by state
- `summary_by_circumstances.csv` - Income statistics by circumstances
- `type_distribution.csv` - Terminal node distribution
- `tree_visualization.png` - Decision tree structure
- `income_distributions.png` - Income distribution by circumstances
- `regional_analysis.png` - Regional comparison plots

### Shapley Decomposition (if RUN_SHAPLEY = TRUE)

Additional files in `outputs/`:
- `shapley_decomposition_results.csv` - Complete Shapley results table
- `shapley_absolute_values.csv` - Absolute contributions to inequality
- `shapley_relative_values.csv` - Relative contributions (%)
- `shapley_max_scaled.csv` - Max-scaled importance (indexed to max=100)
- `shapley_values_plot.png` - Bar chart of Shapley contributions
- `shapley_comparison_plot.png` - Side-by-side absolute vs relative
- `shapley_pareto.png` - Pareto das contribuições
- `shapley_cumulative.png` - Curva acumulada nacional
- `shapley_dumbbell.png` - Comparação absoluto vs relativo
- `shapley_polar.png` - Participação relativa em gráfico polar
- `shapley_relative_values_macro.csv` - Tabela por macrorregião
- `shapley_cumulative_macro.png` - Curva acumulada por macrorregião (linha do Brasil em preto)

## Analysis Methods

### Ex-Ante IOp (Primary)

**Approach**: Decomposes income inequality into:
- **Type Inequality**: Variation between circumstance groups
- **Within Inequality**: Variation within groups

**Methods**:
- **Conditional Inference Tree (CTree)**: Partitions population into "types" based on circumstances
- **Conditional Forest (CForest)**: Ensemble method for smoother predictions

**Metrics**:
- Gini Index (relative inequality)
- MLD (Mean Log Deviation, absolute inequality)

### Shapley Decomposition (Supplementary)

**Approach**: Uses Shapley values to assign each circumstance its marginal contribution to total inequality.

**Features**:
- Accounts for all possible coalitions of circumstances
- Fair allocation of inequality contribution
- Decomposes complete inequality into circumstance contributions plus residual

**Computation**: Permutation-based approach testing all $2^k$ combinations where $k$ = number of circumstances

**Time Complexity**: $O(2^k \times n)$ where $n$ = sample size
- 4 circumstances × 5 trees × 100k observations = several hours

## Configuration

Edit `config.R` to adjust:
- Cross-validation folds
- Tree hyperparameters (mincriterion, minbucket)
- Forest parameters (mtry, ntree)
- Data filters (age, income bounds)

Edit `run_analysis.R` to control Shapley:
```r
RUN_SHAPLEY <- FALSE              # Enable/disable Shapley
SHAPLEY_NTREES <- 5               # Number of bootstrap trees
SHAPLEY_MINCRI <- 0.5             # Min criterion (lower = more splits)
SHAPLEY_MINBU <- 100              # Min bucket size
SHAPLEY_RESAMPLE <- 0.7           # Bootstrap sample size (70%)
```

## Dependencies

### Core
- tidyverse, haven, vroom, expss, gridExtra

### Ex-Ante IOp
- dineq, caret, partykit, gtsummary, gt

### Shapley Decomposition
- trtf, tram, trafotree, libcoin, inum, ATR, mlt, modi, resample, gtools, scales, RColorBrewer

See `requirements.txt` and `setup_packages.R` for complete list.

## Data

**Source**: PNAD 2014 (Pesquisa Nacional por Amostra de Domicílios)
- **Download**: Automatic via IBGE FTP (~500MB)
- **Variables**:
  - Income: Age-adjusted hourly earnings
  - Circumstances: Sex, Ethnicity, Father's Education, Mother's Education
- **Sample**: ~100,000 individuals (filtered to age≥14, valid income)

## Notes

- **Data download**: One-time ~5-10 min, requires internet
- **Ex-ante analysis**: ~2-5 min
- **Shapley decomposition**: Hours to days depending on SHAPLEY_NTREES
- **Recommended setup**: Start with RUN_SHAPLEY=FALSE, then enable for detailed analysis

## References

- Roemer, J. E. (1998). Equality of opportunity. Harvard University Press.
- Brunori, P., Peragine, V., & Serlenga, L. (2019). Inequality of opportunity in Africa.


