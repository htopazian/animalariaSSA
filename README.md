# animalariaSSA  :cow2: :rooster: :goat: :racehorse: :pig2: :sheep: 

Investigating associations between malaria and household animal ownership using DHS data. 


## Directory

```
.
├── 01_data                           # Data files
├── 02_code                           # Coding scripts
|   ├── data_and_libraries.R            # Libraries
|   ├── A_select_surveys.R              # Importing DHS data
|   ├── B_clean_data.R                  # Cleaning DHS data
|   ├── C_spatial_data.R                # Adding spatial variables
|   ├── D_tabulate.R                    # Tables
|   ├── E_regression_bayesian.R         # Models (Bayesian)
|   ├── Functions                       # Functions folder
|   ├── MISC_country_shapefiles         # Importing shapefiles
├── 03_output                         # PDF figures and .rds files
├── animalariaSSA.Rproj               # R.Studio project file
└── README.md                         # Project overview

```

## R package versions

geodata: 0.6-2

INLA: 24.06.27

malariaAtlas:  1.6.3

raster: 3.6-30

rdhs: 0.8.2

sf: 1.0-19

survey: 4.4-2

terra: 1.7-83

R: 4.4.2
