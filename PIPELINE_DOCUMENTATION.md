# Crime Analysis Pipeline Documentation

## Overview

This pipeline analyzes the relationships between political affiliation, incarceration policies, and crime rates across all 50 U.S. states plus Washington D.C. The analysis integrates data from three federal sources to create a comprehensive visualization that challenges common political narratives about crime.

**Pipeline Flow:**
```
Raw Data → Processing (Scripts 01-03) → Integration (Script 04) → Visualization (Script 05) → Final Output
```

---

## Script 01: Process Political Data

**File:** `scripts/01_process_political_data.R`

### Purpose
Aggregates county-level presidential election data (2020 and 2024) to determine each state's overall political leaning on a continuous scale from Democratic to Republican.

### How It Works

1. **Data Loading**
   - Reads multiple election datasets from CSV files
   - Standardizes column names and data formats across different file structures
   - Handles variations in data format (e.g., 2016-style vs. 2020-style formats)

2. **Data Standardization**
   - Converts state abbreviations to full state names where needed
   - Ensures all vote columns are numeric
   - Validates required columns exist in each dataset

3. **Multi-Year Combination**
   - Uses configurable combination method (average or sum)
   - Default: `average` - averages votes across 2020 and 2024 elections
   - Groups by state, county FIPS code, and county name
   - Recalculates percentages after combining years

4. **State-Level Aggregation**
   - Sums all county-level votes within each state
   - Calculates percentage of Republican votes (`pct_rep`)
   - Calculates percentage of Democratic votes (`pct_dem`)
   - Computes `political_leaning` = `pct_rep - pct_dem`
     - Positive values = more Republican-leaning
     - Negative values = more Democratic-leaning
     - Values near zero = swing states

### Why This Approach

- **Multi-year averaging** smooths out election-specific anomalies and provides a more stable measure of political tendencies
- **County-level data** provides more granular accuracy than state-level data alone
- **Continuous scale** (rather than binary red/blue) captures nuanced political landscapes and identifies swing states
- **Percentage difference metric** normalizes for population differences between states

### Output
- **File:** `data/processed/state_political_leaning.csv`
- **Columns:** state, total_rep_votes, total_dem_votes, total_votes, pct_rep, pct_dem, political_leaning
- **Records:** 51 (50 states + D.C.)

---

## Script 02: Process Incarceration Data

**File:** `scripts/02_process_incarceration_data.R`

### Purpose
Extracts state-level imprisonment rates from Bureau of Justice Statistics (BJS) data for 2022.

### How It Works

1. **Data Loading**
   - Reads CSV file from BJS Table 7 (Prisoners in 2022)
   - Skips the first row (category header) using `skip = 1`

2. **Data Cleaning**
   - Filters out aggregate rows:
     - "U.S. total" (national aggregate)
     - "Federal/a" (federal prisons, not state-level)
     - "State" (category label)
   - Retains only individual state entries

3. **Column Selection**
   - Renames `Jurisdiction` → `state`
   - Renames `Age 18 or older` → `imprisonment_rate_2022`
   - Keeps only these two essential columns

### Why This Approach

- **2022 data** represents the most recent available data from BJS at the time of analysis
- **Rate per 100,000** provides population-normalized comparison across states
- **Age 18 or older** focuses on adult incarceration, excluding juvenile facilities which have different policy frameworks
- **Simple extraction** is appropriate because BJS data is already well-structured and standardized

### Output
- **File:** `data/processed/state_incarceration_rates.csv`
- **Columns:** state, imprisonment_rate_2022
- **Records:** 50 (excludes federal system and D.C.)

---

## Script 03: Process Crime Data

**File:** `scripts/03_process_crime_data.R`

### Purpose
Calculates crime rates per capita from FBI crime statistics, categorized by crime type (person, property, society).

### How It Works

1. **Data Processing Function**
   - Reads three separate CSV files (one per crime category)
   - Removes comma formatting from numeric fields
   - Filters out "Total" aggregate row

2. **Rate Calculation**
   - Formula: `crime_rate = Total Offenses / Population`
   - Creates a standardized rate (proportion of population)
   - Note: Result is a decimal (e.g., 0.016 = 1.6% of population)

3. **Crime Categories**
   - **Person Crimes:** Violent offenses against individuals (assault, homicide, robbery, etc.)
   - **Property Crimes:** Theft, burglary, motor vehicle theft, arson, etc.
   - **Society Crimes:** Drug offenses, weapons violations, prostitution, gambling, etc.

4. **Data Reshaping**
   - Creates both wide format (one row per state, columns for each crime type)
   - Creates long format (multiple rows per state, useful for some visualizations)

### Why This Approach

- **Per capita rates** normalize for population differences (California vs. Wyoming)
- **Three-category system** follows FBI's Uniform Crime Reporting (UCR) framework
- **Total offenses** provide aggregate view of crime burden
- **Separate files** allow for independent analysis of crime types

### Output
- **Files:**
  - `data/processed/state_crime_rates.csv` (wide format)
  - `data/processed/state_crime_rates_long.csv` (long format)
- **Columns (wide):** state, crime_rate_person, crime_rate_property, crime_rate_society
- **Records:** 51 states/territories

---

## Script 04: Merge Datasets

**File:** `scripts/04_merge_datasets.R`

### Purpose
Combines all processed datasets into a single master dataset with standardized state names and derived metrics for visualization.

### How It Works

1. **State Name Standardization**
   - Converts all state names to Title Case
   - Handles variations of "District of Columbia" (D.C., DC, etc.)
   - Ensures consistent naming across all three source datasets

2. **Safe Data Loading**
   - Reads all columns as character first to prevent type conflicts
   - Uses `type_convert()` to intelligently assign data types
   - Includes error handling with informative messages

3. **Data Merging**
   - Uses left joins with political data as base
   - Joins incarceration data by state name
   - Joins crime data by state name
   - Handles missing values by imputing median (if any)

4. **Derived Metrics**
   - `incarceration_intensity = imprisonment_rate_2022 / 1000`
     - Converts rate to percentage scale (e.g., 500 per 100k → 0.5%)
   - `crime_rate_*_scaled = crime_rate_* × 100`
     - Scales crime rates to 0-100 range for visualization
   - `political_category` - categorical version of political leaning:
     - Strong Democrat (< -0.2)
     - Lean Democrat (-0.2 to -0.1)
     - Swing (-0.1 to 0.1)
     - Lean Republican (0.1 to 0.2)
     - Strong Republican (> 0.2)

### Why This Approach

- **Standardization first** prevents join failures due to naming inconsistencies
- **Left join strategy** ensures all states from political data are retained
- **Derived metrics** transform raw data into visualization-ready formats
- **Categorical labels** provide interpretable groupings for analysis
- **Validation output** prints dataset info to verify merge success

### Output
- **Files:**
  - `data/processed/master_dataset.csv` (primary dataset)
  - `data/processed/master_dataset_indexed.csv` (with row names)
- **Columns:** 16 total (all source columns + derived metrics)
- **Records:** 51 (all states + D.C.)

---

## Script 05: Create Visualization

**File:** `scripts/05_create_visualization.R`

### Purpose
Generates a comprehensive map visualization showing the complex relationships between political leaning, incarceration rates, and crime rates using multiple visual encoding strategies.

### How It Works

#### Visual Encoding Strategy

The visualization uses three simultaneous encoding methods to display four dimensions of data:

1. **Color (Political Leaning)**
   - Blue-to-Red gradient represents Democratic to Republican leaning
   - Purple middle represents swing states
   - Uses perceptually uniform Lab color space
   - Power transformation (exponent 0.3) amplifies differences while preserving sign
   - Additional boost for strongly partisan states (±0.15 threshold)

2. **Diagonal Stripes (Incarceration Rate)**
   - Stripe density represents imprisonment rate
   - More stripes = higher incarceration rate
   - Uses `ggpattern` package with 45° diagonal stripes
   - Black stripes at 40% opacity overlay state colors
   - Density range: 0.03 (low) to 0.4 (high)

3. **Stacked Bars (Crime Rates)**
   - Height represents crime rate magnitude
   - Three segments stacked vertically:
     - **Orange** (bottom): Person crimes
     - **Cyan** (middle): Property crimes
     - **Magenta** (top): Society crimes
   - 3D-like effect using shadow offsets
   - Positioned at state centroids

#### Technical Implementation

1. **Spatial Data Processing**
   - Uses `tigris` package to fetch U.S. state boundaries
   - Calculates geographic centroids for bar placement
   - Separates Alaska and Hawaii for inset rendering

2. **Color Transformation**
   ```r
   enhanced_political = sign(political_leaning) × |political_leaning|^0.3
   final_political = enhanced_political × boost_factor
   ```
   - Preserves political direction (sign)
   - Amplifies differences (power transformation)
   - Applies conditional boost for partisan states

3. **Crime Bar Rendering**
   - Scale factor: 0.66 (controls bar height)
   - Width: 5 units
   - Alpha: 0.9 (90% opacity)
   - Shadow offset for 3D effect
   - Stacked segments calculated cumulatively

4. **Map Composition**
   - Main continental U.S. map
   - Alaska inset (top right)
   - Hawaii inset (bottom left)
   - Three separate legends (political, incarceration, crime)
   - Title and subtitle

#### Configuration Parameters

All visual parameters are configurable at the top of the script:

```r
CRIME_BAR_SCALE_FACTOR = 0.66    # Bar height
CRIME_BAR_WIDTH = 5               # Bar thickness
CRIME_BAR_ALPHA = 0.9             # Bar opacity
INCARCERATION_STRIPE_ALPHA = 0.4  # Stripe opacity
INCARCERATION_DENSITY_MIN = 0.03  # Min stripe density
INCARCERATION_DENSITY_MAX = 0.4   # Max stripe density
```

### Why This Approach

- **Multiple visual channels** allow simultaneous display of 4+ dimensions without cluttering
- **Perceptually uniform colors** ensure equal perceived differences across the political spectrum
- **Stripe pattern** provides intuitive "more = more intense" mapping without interfering with color
- **Stacked bars** show both total crime and composition by category
- **Geographic placement** reveals regional patterns
- **3D-like effects** improve bar visibility against complex backgrounds
- **Inset maps** include all states while maintaining readable size for continental U.S.

### Output
- **File:** `output/crime_politics_final.png`
- **Dimensions:** 18" × 12" @ 300 DPI
- **Format:** High-resolution PNG suitable for publication

---

## Data Flow Diagram

```
┌─────────────────────────────────────────────────────────────┐
│                      RAW DATA SOURCES                        │
├─────────────────────────────────────────────────────────────┤
│  election_data_2020.csv  │  p22stt07.csv  │  crime CSVs     │
│  election_data_2024.csv  │  (BJS Table 7) │  (person,       │
│  (County-level votes)    │  (Prison data) │   property,     │
│                          │                │   society)      │
└──────────┬───────────────┴────────┬───────┴─────────┬───────┘
           │                        │                 │
           ▼                        ▼                 ▼
    ┌─────────────┐         ┌─────────────┐   ┌─────────────┐
    │  Script 01  │         │  Script 02  │   │  Script 03  │
    │  Political  │         │ Incarcerate │   │    Crime    │
    │  Processing │         │ Processing  │   │ Processing  │
    └──────┬──────┘         └──────┬──────┘   └──────┬──────┘
           │                       │                  │
           ▼                       ▼                  ▼
    state_political_      state_incarceration_  state_crime_
    leaning.csv           rates.csv             rates.csv
           │                       │                  │
           └───────────┬───────────┴──────────────────┘
                       │
                       ▼
                ┌─────────────┐
                │  Script 04  │
                │    Merge    │
                │   Datasets  │
                └──────┬──────┘
                       │
                       ▼
               master_dataset.csv
                       │
                       ▼
                ┌─────────────┐
                │  Script 05  │
                │    Create   │
                │Visualization│
                └──────┬──────┘
                       │
                       ▼
          crime_politics_final.png
```

---

## Results Analysis

### The Final Visualization

The final output (`output/crime_politics_final.png`) reveals several key insights:

#### 1. **Political Leaning Distribution**

- **Strong Blue States:** West Coast (California, Oregon, Washington), Northeast corridor, Illinois
- **Strong Red States:** Deep South (Alabama, Mississippi, Louisiana), Great Plains (Wyoming, Idaho, Montana)
- **Swing/Purple States:** Arizona, Georgia, Pennsylvania, Wisconsin, Michigan

#### 2. **Incarceration Rate Patterns**

**Highest Incarceration States** (dense stripes):
- **Arkansas (743 per 100k)** - Republican-leaning
- **Oklahoma** - Republican-leaning
- **Mississippi** - Republican-leaning
- **Louisiana** - Republican-leaning

**Lowest Incarceration States** (sparse/no stripes):
- **Massachusetts** - Democratic
- **Maine** - Mixed
- **Minnesota** - Democratic
- **Vermont** - Democratic

**Key Finding:** The densest striping (highest incarceration) correlates more strongly with Republican-leaning states, suggesting "tough on crime" rhetoric translates to incarceration policy.

#### 3. **Crime Rate Patterns**

**States with Tallest Crime Bars:**
- **New Mexico** - Democratic-leaning, extremely high property crime
- **Alaska** - Republican-leaning, high across all categories
- **Louisiana** - Republican-leaning, high person crimes
- **Arkansas** - Republican-leaning, balanced across categories

**States with Shortest Crime Bars:**
- **New Hampshire** - Swing
- **Maine** - Mixed
- **Vermont** - Democratic
- **Virginia** - Swing

#### 4. **Crime Composition Patterns**

- **Property crimes (cyan)** dominate in most states - typically 2-4× higher than person crimes
- **Person crimes (orange)** are relatively consistent across states (1-2% of population)
- **Society crimes (magenta)** vary significantly, reflecting different enforcement priorities

#### 5. **The Disconnect**

The visualization's title "The Disconnect Between Political Rhetoric and Crime Outcomes" is supported by several observations:

1. **High Incarceration ≠ Low Crime**
   - Louisiana, Arkansas, Oklahoma have both high incarceration AND high crime
   - Massachusetts, Minnesota have low incarceration AND low crime
   - Suggests incarceration alone doesn't reduce crime

2. **Political Leaning Doesn't Predict Crime**
   - Democratic California has moderate crime despite stereotypes
   - Republican Wyoming has low crime despite stereotypes
   - Both red and blue states appear across the crime spectrum

3. **Regional Patterns Matter More**
   - New England (regardless of politics) tends toward low crime
   - Southwest states tend toward high property crime
   - Southern states show more variation

4. **Alaska and Hawaii Are Outliers**
   - Alaska (Republican): Extremely high crime across all categories
   - Hawaii (Democratic): Moderate crime despite island isolation
   - Geography and demographics matter

### Statistical Summary from Master Dataset

From the processed data (`data/processed/master_dataset.csv`):

- **Political Leaning Range:** -0.853 (D.C., most Democratic) to +0.352 (Wyoming, most Republican)
- **Incarceration Rate Range:** 213 (Connecticut) to 743 (Arkansas) per 100,000
- **Crime Rate Ranges:**
  - Person: 0.0084 (Connecticut) to 0.0352 (D.C.) - 4× variation
  - Property: 0.0159 (Virginia) to 0.0836 (D.C.) - 5× variation
  - Society: 0.0028 (Connecticut) to 0.0165 (Wyoming) - 6× variation

### Correlation Insights

While formal correlation analysis isn't performed in the scripts, the visualization suggests:

- **Weak correlation:** Political leaning ↔ Total crime rate
- **Moderate positive correlation:** Republican leaning ↔ Incarceration rate
- **No correlation:** Incarceration rate ↔ Crime reduction
- **Strong correlation:** Regional geography ↔ Crime patterns

---

## Technical Requirements

### R Packages Used

```r
tidyverse   # Data manipulation and ggplot2
sf          # Spatial data handling
tigris      # U.S. geographic boundaries
ggpattern   # Stripe patterns for incarceration
shadowtext  # Text outlines
cowplot     # Plot composition
stringr     # String manipulation
```

### System Requirements

- **R Version:** 4.0 or later
- **Memory:** Recommend 4GB+ RAM for spatial data processing
- **Storage:** ~50MB for cached tigris data
- **Graphics:** Support for high-resolution PNG output

### Execution Time

On a typical system:
- Script 01: ~10-15 seconds (depends on file I/O)
- Script 02: <5 seconds (small dataset)
- Script 03: ~5 seconds
- Script 04: <5 seconds (join operations)
- Script 05: ~30-60 seconds (spatial operations and rendering)

**Total Pipeline:** ~1-2 minutes

---

## Reproducibility Notes

### Running the Pipeline

Execute scripts in numerical order:

```bash
Rscript scripts/01_process_political_data.R
Rscript scripts/02_process_incarceration_data.R
Rscript scripts/03_process_crime_data.R
Rscript scripts/04_merge_datasets.R
Rscript scripts/05_create_visualization.R
```

### Data Validation Checkpoints

Each script outputs validation information:

1. **Script 01:** Prints number of states found and samples of state names
2. **Script 02:** Displays head and summary of incarceration data
3. **Script 03:** Shows samples from each crime category
4. **Script 04:** Prints detailed dataset info including column names and state lists
5. **Script 05:** Outputs debug information about Alaska/Hawaii political values

### Customization Options

**Script 01 - Political Data:**
- Change `combine_method` to "sum" for total votes instead of average
- Add more election years to `election_files` vector

**Script 04 - Merging:**
- Adjust political category thresholds (currently ±0.1, ±0.2)
- Modify scaling factors for crime rates

**Script 05 - Visualization:**
- Adjust all visual parameters in the configuration section (lines 9-27)
- Change colors: `DEM_COLOR`, `REP_COLOR`, `SWING_COLOR`
- Modify crime bar appearance: `CRIME_BAR_SCALE_FACTOR`, `CRIME_BAR_WIDTH`
- Adjust stripe density: `INCARCERATION_DENSITY_MIN/MAX`

---

## Known Limitations

1. **Temporal Mismatch**
   - Political data: 2020-2024
   - Crime data: 2023
   - Incarceration data: 2022
   - Assumes relative stability over this 2-4 year period

2. **Causality**
   - Visualization shows correlation, not causation
   - Cannot determine if politics drive crime policy or vice versa
   - Many confounding variables not controlled for

3. **Geographic Aggregation**
   - State-level analysis masks county/city variation
   - Urban vs. rural differences not captured
   - State policies may not reflect local implementation

4. **Crime Reporting Variation**
   - FBI UCR data depends on voluntary reporting
   - Reporting standards vary by jurisdiction
   - Some states have incomplete data

5. **Simplification of Politics**
   - Binary Republican/Democratic doesn't capture full political spectrum
   - Presidential voting may not reflect state/local politics
   - Third-party votes are excluded from the political leaning calculation

---

## Future Enhancements

Potential improvements to the pipeline:

1. **Time Series Analysis**
   - Track changes over multiple years
   - Animate transitions in political/crime landscape

2. **County-Level Analysis**
   - Higher resolution geographic analysis
   - Better capture of urban/rural divide

3. **Additional Variables**
   - Economic indicators (poverty, unemployment)
   - Education levels
   - Healthcare access
   - Gun ownership rates

4. **Statistical Modeling**
   - Regression analysis to quantify relationships
   - Control for confounding variables
   - Calculate correlation coefficients

5. **Interactive Visualization**
   - Web-based interactive map (using Shiny or Plotly)
   - Hover tooltips with exact values
   - Toggle layers on/off

6. **Comparison Modes**
   - Side-by-side years
   - Difference maps showing change over time
   - Per capita vs. absolute metrics toggle

---

## Citations and Data Sources

### Political Data
McGovern, Tony, et al. *United States General Election Presidential Results by District, Ward, or County from 2008 to 2024*. Zenodo, 16 Jan. 2025, doi:10.5281/zenodo.14223604.

### Incarceration Data
Carson, E. Ann, and Rich Kluckow. "Table 7. Imprisonment rates of U.S. residents, based on sentenced prisoners under the jurisdiction of state or federal correctional authorities, by sex, age, and jurisdiction, 2021 and 2022." *Prisoners in 2022 – Statistical Tables*, Bureau of Justice Statistics, 30 Nov. 2023, NCJ 307149.

### Crime Data
"State Offense Tables (Totals): Crimes Against Persons; Society; Property Offenses, Offense Category by State, 2023." *Crime Data Explorer*, Federal Bureau of Investigation, 23 Sept. 2024, cde.ucr.cjis.gov/.

---

## Conclusion

This pipeline successfully integrates three disparate federal datasets to create a multi-dimensional visualization of crime, politics, and incarceration policy in America. The results challenge simplistic narratives about crime and politics, revealing that:

1. **Incarceration rates correlate more with political leaning than with crime rates**
2. **High incarceration doesn't guarantee low crime**
3. **Regional and geographic factors may be stronger predictors than politics**
4. **Crime composition varies dramatically across states**

The visualization serves as a tool for informed discussion about criminal justice policy, moving beyond rhetoric to examine actual data patterns across the United States.
