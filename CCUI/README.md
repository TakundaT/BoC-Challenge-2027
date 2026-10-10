# Canadian Consumer Uncertainty Index (CCUI)

## Overview
Building an economic uncertainty index to measure how uncertain the average Canadian household is about its future economic situation.

## Formula
```
CCUI(t) = 0.3(Inflation Uncertainty) + 0.25(Job Loss Expectations) + 
          0.2(Consumer Confidence - 1) + 0.15(Forecast Disagreement) + 
          0.1(Anxiety)
```

## Components & Data Sources

### 1. Inflation Expectations Uncertainty (30% weight)
- **Source:** Bank of Canada Consumer Expectations Survey
- **Rationale:** Uncertainty about inflation causes households to delay spending
- **Data:** Measure of dispersion/uncertainty in inflation expectations

### 2. Job Loss Expectations (25% weight)
- **Source:** Bank of Canada Consumer Expectations Survey / Statistics Canada Labor Force Survey
- **Rationale:** Direct measure of household income uncertainty
- **Data:** Probability/percentage of households expecting job loss

### 3. Consumer Confidence (20% weight)
- **Source:** Conference Board of Canada Consumer Confidence Index
- **Rationale:** Captures household sentiment about economic conditions
- **Adjustment:** (Index - 1) for normalization

### 4. Inflation Forecast Disagreement (15% weight)
- **Source:** Expert forecasters (BoC, Statistics Canada, private economists)
- **Rationale:** Households indirectly experience this uncertainty
- **Data:** Standard deviation or range of inflation forecasts

### 5. Consumer Anxiety Index (10% weight)
- **Source:** Google Trends data for keywords: recession, inflation, layoffs, mortgage rates
- **Alternative:** Reddit/X sentiment analysis
- **Rationale:** Novel measure capturing real-time sentiment on economic concerns

## Project Structure
```
CCUI/
├── README.md                   # This file
├── 01_data_import.R           # Load data from sources
├── 02_data_cleaning.R         # Clean and validate data
├── 03_ccui_calculation.R      # Calculate CCUI components and index
├── 04_testing.R               # Unit tests and validation
├── 05_visualization.R         # Create plots and figures
├── data/
│   ├── raw/                   # Original data files
│   └── processed/             # Cleaned data
└── output/
    ├── figures/               # Generated plots
    └── results/               # Analysis results
```

## Development Workflow
1. Import data from each source
2. Clean and validate each component
3. Normalize components to comparable scales
4. Aggregate using weights
5. Test calculations and validate
6. Create visualizations

## Next Steps
- [ ] Set up R environment and dependencies
- [ ] Create data import scripts for each source
- [ ] Develop data cleaning pipeline
- [ ] Implement component calculations
- [ ] Build testing framework
- [ ] Generate visualizations
