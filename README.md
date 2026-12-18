# Laboratory of Data Science

An academic Business Intelligence project for integrating, transforming and analysing tennis tournament data through a complete data-warehouse workflow.

**Technologies:** Python, R, SQL Server, SQL Server Integration Services (SSIS), SQL Server Analysis Services (SSAS), Multidimensional Expressions (MDX), and Power BI

## Project Overview

This repository documents a three-stage Laboratory of Data Science project.

1. **Data preparation and modeling** - transform a denormalised tennis dataset into structured fact and dimension data.
2. **Data integration** - load the cleaned data into SQL Server and implement SSIS packages for ETL processing.
3. **OLAP analysis and reporting** - build a SSAS multidimensional cube and a Power BI report, then query the cube with MDX.

The project covers the complete BI process: source analysis, data cleaning, relational modeling, ETL, multidimensional modeling, OLAP querying and reporting.

## Architecture

```text
CSV and reference datasets
            |
            v
Python / R data preparation
            |
            v
SQL Server relational database
            |
            v
SSIS data integration packages
            |
            v
SSAS OLAP cube
       /            \
      v              v
MDX queries      Power BI report
```

## Key Features

### Data preparation

- Split the source tennis data into related datasets:
  - `Match`
  - `Tournament`
  - `Player`
  - `Geography`
  - `Date`
- Derive player gender and year of birth.
- Generate quarter and date attributes.
- Deduplicate players and tournaments.
- Clean and inspect data with Python, R and Jupyter notebooks.

### ETL and data integration

- Populate SQL Server tables with `pyodbc`.
- Use parameterised inserts to load match, tournament, player, geography and date records.
- Commit match records in batches during database loading.
- Implement SSIS packages for three integration assignments.
- Replace selected lookup, sort and merge steps with lookup operations to reduce processing complexity.

### OLAP cube

- Define Tournament, Player and Geography dimensions.
- Model a match-oriented multidimensional structure.
- Use winner and loser rank points as analytical measures.
- Define tournament time dimensions by day, month, quarter and year.
- Create partitions and a deployment-ready SSAS project.

### Reporting and analysis

- Provide a Power BI report in `Assignment 4.pbix`.
- Calculate:
  - year-over-year winner rank-point increases;
  - country rank points as a percentage of continental totals;
  - loser rank points as a percentage of continental and yearly totals.
- Demonstrate calculated members, hierarchies, sets and filters in MDX.

## Repository Structure

```text
Laboratory-of-Data-Science/
├── LDS_Part1_Group17/
│   ├── Assignment_1.py                 # Source-data split and dimensional tables
│   ├── Assignment_2.py                 # SQL Server loading script
│   ├── DataSet/                        # Tennis and reference CSV files
│   └── DataUnderstanding_Cleaning/     # Cleaning and exploratory notebooks/scripts
├── LDS_Part2_Group17/
│   ├── Ass_0.csv
│   ├── Ass_1.csv
│   ├── Ass_2.csv
│   ├── LDS-Group17(SecondPart)/        # SSIS solution and packages
│   └── Updates_Part2.md                # Second-phase documentation
├── LDS_Part3_Group17/
│   ├── Assignment 4.pbix               # Power BI report
│   ├── Group17_LDS(Part Three)/        # SSAS multidimensional project
│   ├── LDS-MDXAllQueries.mdx           # MDX analysis queries
│   └── Group17_LDS(Part Three).sln
└── README.md
```

## Data Model

The project separates match data from its descriptive dimensions:

| Table | Purpose |
|---|---|
| `Match2` | Match facts, scores, participants and ranking metrics |
| `Tournament` | Tournament identifiers, surface, level and organisational attributes |
| `Player` | Player identity, country, gender, handedness and birth year |
| `Geography` | Country, continent and language |
| `Date` | Date, day, month, year and quarter |

The multidimensional model extends this structure with Player, Geography and Tournament dimensions and winner/loser rank-point measures.

## MDX Analysis Examples

The `LDS-MDXAllQueries.mdx` file contains three main analyses:

1. **Year-over-year rank points**
   - Compare winner rank points with the previous year.
   - Calculate the percentage increase.

2. **Country share within a continent**
   - Calculate country winner rank points as a percentage of the continent total.

3. **High-impact losing players**
   - Identify losers whose rank points exceed 10% of continental totals for a given year.

## Getting Started

### Part 1: Python data preparation

The Python scripts use standard CSV files and `pyodbc` for SQL Server loading.

```bash
cd LDS_Part1_Group17
python Assignment_1.py
```

Before running `Assignment_2.py`, update the SQL Server connection settings and database objects to match your local or course environment.

```bash
python Assignment_2.py
```

### Part 2: SSIS

Open `LDS_Part2_Group17/LDS-Group17(SecondPart)/LDS-Group17(SecondPart).sln` in **SQL Server Data Tools** or **Visual Studio** with the SSIS extension.

Update the flat-file and SQL Server connection managers before executing:

- `Assignment0.dtsx`
- `Assignment1.dtsx`
- `Assignment2.dtsx`

### Part 3: SSAS and Power BI

Open:

- `LDS_Part3_Group17/Group17_LDS(Part Three).sln` for the SSAS project;
- `LDS_Part3_Group17/Assignment 4.pbix` for the Power BI report.

Configure the SSAS data source, deployment target and SQL Server connection for your environment.

## Requirements

- Python 3
- Python package `pyodbc`
- Microsoft SQL Server
- SQL Server Integration Services
- SQL Server Analysis Services
- SQL Server Data Tools or Visual Studio with BI project support
- Power BI Desktop
- An ODBC driver for SQL Server

## Performance and Optimization

The second project stage replaced selected read, sort and merge operations with lookup operations. This made the integration flow more direct and reduced unnecessary processing in the SSIS assignments.

No runtime benchmark or end-to-end execution count was preserved in the repository, so performance gains should be described as implementation improvements rather than quantified claims until measurements are available.

## Project Notes

- Database names and connection details are environment-specific.
- The original scripts should not be shared with credentials or secrets committed in source code.
- The source data is an academic tennis dataset; row counts and final report metrics are not included in the repository and should be added only if verified.

## Technologies

| Area | Technology |
|---|---|
| Programming | Python, R |
| Database | Microsoft SQL Server |
| ETL | SSIS |
| OLAP | SSAS |
| Query language | MDX |
| Reporting | Power BI |
| Data format | CSV |

## Authors

- Martina Trigilia
- Gianni Andreozzi

## License

This repository is an academic project. A license can be added if the project is intended for public reuse.
