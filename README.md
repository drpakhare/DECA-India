# DCEA-India: Equity-Informed Health Technology Assessment Toolkit

> **Prototype v2.0** | Analogous to WHO's HEAT — purpose-built for DCEA in India

## Overview

DCEA-India is an open-source R/Shiny platform combining **health inequality measurement** (WHO HEAT-equivalent) with **Distributional Cost-Effectiveness Analysis** for India's Health Technology Assessment ecosystem ([HTAIn](https://htain.icmr.org.in/)). It quantifies *who benefits* and *who bears the opportunity costs* of health spending decisions, stratified by wealth, caste, geography, and other equity-relevant variables.

**Methodology based on:** Cookson R, Griffin S, Norheim OF, Culyer AJ, eds. (2020). *Distributional Cost-Effectiveness Analysis.* Oxford University Press; WHO HEAT Technical Notes.

## Three Integrated Modules

### Module 1: Inequality Explorer (HEAT-equivalent)
- **9 standard inequality measures:** SII, RII, Concentration Index, Atkinson Index, Theil Index, PAR, PAF, Absolute Gap, Relative Gap
- **4 inequality dimensions:** Wealth quintile, Social group (caste), Urban/Rural, State
- **10 health indicators:** U5MR, IMR, NMR, Life Expectancy, HALE, Hypertension, Diabetes, Tobacco, Healthcare Utilisation, OOP Expenditure
- **Interactive visualizations:** Equiplots, bar charts, concentration curves, Atkinson sensitivity plots

### Module 2: QALE Estimation (Planned)
- Quality-adjusted life expectancy from survey mortality data and GBD disability weights
- Stratified by equity-relevant subgroups

### Module 3: Full DCEA Pipeline
- Baseline QALE estimation from survey data
- Net Health Benefit with subgroup-specific opportunity costs
- Atkinson inequality index (pre/post intervention)
- Equity weights derived from inequality aversion parameter (ε)
- Equity-Weighted Net Health Benefit
- Social welfare function comparison
- Health Equity Impact Plane visualization
- Probabilistic Sensitivity Analysis (PSA)
- 8 built-in Indian case studies

## Indian Data Integration
- **NFHS-5 (2019-21):** Mortality, morbidity, risk factors, healthcare utilization by wealth quintile, caste, and rural/urban
- **NSSO 75th Round:** Healthcare expenditure and catastrophic spending by socioeconomic group
- **SRS / GBD 2021:** Life expectancy, HALE, disability weights

## Getting Started

### Run Locally
```r
# Clone the repository
git clone https://github.com/drpakhare/DCEA-India.git

# Open DECA-India.Rproj in RStudio, then:
shiny::runApp()
```

### Deploy on shinyapps.io
```r
# See deploy.R for full instructions
rsconnect::deployApp()
```

## Project Structure
```
DECA-India/
├── app.R                        # Main Shiny application (UI + Server)
├── R/
│   ├── dcea_engine.R            # Core DCEA computation functions
│   └── inequality_measures.R    # HEAT-equivalent inequality measures
├── data/
│   └── india_health_data.R      # Pre-loaded Indian survey datasets
├── deploy.R                     # shinyapps.io deployment script
└── README.md
```

## DCEA Methodology

### Core Framework
1. **Explore inequality** using standard measures (Module 1)
2. **Define subgroups** by equity-relevant variables (wealth, caste, geography)
3. **Estimate baseline QALE** from national survey data
4. **Specify intervention** costs (ΔC) and health effects (ΔE) by subgroup
5. **Calculate NHB** accounting for health opportunity costs of spending
6. **Apply equity weights** based on inequality aversion parameter (ε)
7. **Compute EW-NHB** and inequality indices (Atkinson)
8. **Visualize** on Health Equity Impact Plane

### Key Formulas
- **NHB_i** = ΔE_i − (ΔC_i / k) − h_opp_i
- **Atkinson Index** = 1 − EDE / μ
- **Concentration Index** = (2/μ) · cov(h_i, R_i)
- **Equity Weight** = h_i^(−ε) / Σ(π_j · h_j^(−ε))

## Data Provenance

The prototype uses pre-computed stratified estimates with documented provenance:
- **[D]** Direct from published report/table
- **[M]** Modelled from published aggregates using known gradients
- **[P]** From published peer-reviewed study

Full implementation will use unit-level microdata from NFHS-5/6, NSSO, and SRS.

## Roadmap

| Phase | Description | Status |
|-------|-------------|--------|
| 1 | Inequality Explorer (HEAT-equivalent) + Core DCEA | ✅ Current |
| 2 | Unit-level NFHS-5 microdata integration | 🔲 Planned |
| 3 | Extended health state life tables by equity strata | 🔲 Planned |
| 4 | Decision model templates with DCEA wrapper | 🔲 Planned |
| 5 | Validation against CHE York DCEA tools | 🔲 Planned |
| 6 | Training module for HTAIn network | 🔲 Planned |


## References

1. Cookson R, Griffin S, Norheim OF, Culyer AJ, eds. (2020). *Distributional Cost-Effectiveness Analysis.* Oxford University Press.
2. Asaria M, Griffin S, Cookson R, Whyte S, Tappenden P (2015). Distributional Cost-Effectiveness Analysis. *Medical Decision Making*.
3. WHO (2023). Health Equity Assessment Toolkit (HEAT). WHO.
4. Ochalek J, Lomas J, Claxton K (2018). Estimating health opportunity costs in LMICs. *BMJ Global Health*.

## License

MIT License
