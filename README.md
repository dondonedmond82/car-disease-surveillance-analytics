# Ebola and COVID-19 Disease Surveillance Analytics System

Real-time disease surveillance system for the Ministry of Health. ETL pipelines combine epidemiological records from several regions and send SMS alerts when KPIs cross set thresholds. Includes Tableau and Power BI dashboards and spatial maps to track cases. The GitHub repository reproduces the pipeline, alerts and dashboards on simulated data.

- **Year:** 2020
- **Location:** Central African Republic
- **Client:** World Health Organization (WHO), in support of the Ministry of Health
- **Position held:** Data Manager & Analyst Consultant
- **Built with:** R, Shiny, plotly, SQLite, R Markdown
- **Data:** 100% simulated. No real patient, case or health facility data is included.
- **Author:** Edmond Dondon

---

## What the application does

An **R Shiny web application** on top of an **ETL pipeline**:

1. **Weekly reports arrive.** Each health region sends one CSV file per week with a report per district and disease (COVID-19 and Ebola). The simulator creates these files with realistic problems: names spelled in different ways, two week formats (`2020-W24`, `S24-2020`), two date formats, missing and late reports, resent reports, impossible values and `N/A` strings.
2. **The ETL** loads only the new files, then:
   - **validates and cleans** the reports. Errors reject a report with the reason; warnings keep it but flag it; when a report is resent, the latest version replaces the earlier one.
   - **computes indicators** per district, region and country: cases, deaths, incidence per 100,000, cumulative cases, attack rate, case fatality rate, test positivity, week-on-week growth, report completeness and timeliness.
   - **forecasts** COVID-19 cases for the next 4 weeks (quasi-Poisson trend with an 80% interval) and flags districts expected to go above the epidemic threshold.
   - **raises alerts** from KPI rules (epidemic threshold, sudden rise, high positivity, high case fatality, any confirmed Ebola case, clusters of suspected Ebola cases, missing reports) and **sends SMS** to the national and regional focal points for the latest week.
   - **saves** everything to a SQLite database and writes **CSV exports for Tableau and Power BI**.
3. **The dashboard** updates by itself when the database changes (it checks every 3 seconds).

## Dashboard pages

| Page | Content |
|---|---|
| **Overview** | Key figures for the selected week (cases, deaths, positivity or suspected cases, alerts), the epidemic curve by health region, reporting completeness and a district table |
| **Map** | Spatial tracking: bubbles by district for weekly cases, incidence or cumulative cases per 100,000, with districts in alert highlighted |
| **Trends** | Weekly cases, deaths and positivity, and cumulative cases with case fatality, for the country, a region or a district |
| **Forecast** | Expected cases for the next 4 weeks with the epidemic threshold, and the districts forecast above it |
| **Alerts** | Every alert raised, the rules, the SMS log and a "Send a test SMS" button |
| **Data quality** | Completeness and timeliness heat map (district × week), validation rule results, rejected reports and ETL run history |
| **Reports** | Download a publication-ready weekly situation report (HTML) and CSV data for Tableau and Power BI |

The sidebar filters every page by **disease**, **health region** and **epidemiological week**. The **"Receive next week's reports"** button simulates a new week of reports arriving and runs the ETL, so you can watch the dashboard and alerts update in real time.

## Project structure

```
car-disease-surveillance-analytics/
├── app.R                       # Shiny web application (UI and server)
├── R/                          # loaded automatically by Shiny
│   ├── config.R                # configuration, name standardisation, epi weeks
│   ├── simulate.R              # simulated weekly regional reports
│   ├── validate.R              # validation and cleansing rules
│   ├── kpis.R                  # district, region and national indicators
│   ├── forecast.R              # short-term forecasts
│   ├── alerts.R                # alert rules and SMS sending
│   └── pipeline.R              # ETL, SQLite database, exports
├── config/
│   ├── regions.yaml            # health regions, districts, populations, diseases
│   └── alerts.yaml             # alert rules, SMS settings, recipients
├── reports/
│   └── situation_report.Rmd    # weekly situation report template
├── dashboards/README.md        # connecting Tableau and Power BI
├── scripts/run_etl.R           # run the ETL from the command line or a scheduler
├── data/
│   ├── raw/                    # incoming regional report files (CSV)
│   └── exports/                # CSV files for Tableau and Power BI
├── tests/                      # testthat tests
├── install.R                   # installs the R packages
└── Dockerfile
```

## Getting started

### 1. Install R and the packages

Install **R 4.2 or newer** (https://cran.r-project.org) and, ideally, **RStudio** (it includes Pandoc, needed for the situation report). Then, from the project folder:

```r
source("install.R")
```

or in PowerShell / a terminal: `Rscript install.R`

### 2. Launch the web application

**In RStudio:** open `app.R` and click **Run App**.

**In R:**

```r
shiny::runApp()
```

**In PowerShell:**

```powershell
cd "C:\path\to\car-disease-surveillance-analytics"
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

The application opens in your browser (or go to the address shown, e.g. `http://127.0.0.1:XXXX`). On the first launch it creates 30 weeks of simulated reports and runs the ETL, which takes a few seconds.

### 3. Run the ETL separately (optional)

```powershell
Rscript scripts/run_etl.R               # load new report files from data/raw
Rscript scripts/run_etl.R --simulate    # simulate next week's reports, then load them
```

Schedule this command (Windows Task Scheduler or cron) to process new files automatically. An open dashboard picks up the new data by itself.

To use your own data, put report files with the same columns in `data/raw/` (one file per region and week, named like `2020-W24_RS1.csv`).

### 4. Run the tests

```powershell
Rscript tests/testthat.R
```

54 tests cover name and format standardisation, every validation rule, duplicate handling, the indicators, the alert rules, SMS dispatch and masking, forecasts, and an incremental ETL run.

### Docker

```bash
docker build -t surveillance-app .
docker run --rm -p 3838:3838 surveillance-app
```

Then open http://localhost:3838.

## SMS alerts

SMS sending is **simulated by default**: messages are written to the SMS log in the dashboard and nothing is sent. To send real messages with Twilio, set these environment variables (for example in a `.Renviron` file, which is not committed to Git):

```
SMS_MODE=twilio
TWILIO_ACCOUNT_SID=...
TWILIO_AUTH_TOKEN=...
TWILIO_FROM=+1...
SMS_PHONE_NATIONAL=+236...
SMS_PHONE_RS1=+236...      # one per health region, RS1 to RS7
```

Only alerts for the latest week are sent, and each alert is sent only once. Older alerts found when history is loaded are logged as "not sent (historical)". Phone numbers are masked in the log (`***01`).

Example message:

```
[SURV-RCA] CRITICAL ALERT Ebola virus disease - Mbomou (RS6) 2020-W37: Confirmed Ebola case. 2 (threshold 0), 2 cases.
```

## Alert rules

Set in `config/alerts.yaml`:

| Rule | Disease | Condition |
|---|---|---|
| Epidemic threshold | COVID-19 | Weekly incidence above 5 per 100,000 (at least 5 cases) |
| Sudden rise | COVID-19 | Cases up more than 50% on the previous week (at least 10 cases) |
| High positivity | COVID-19 | Test positivity above 10% (at least 30 tests) |
| High case fatality | COVID-19 | Case fatality rate above 5% (at least 20 cumulative cases) |
| Confirmed case | Ebola | Any confirmed case (critical) |
| Suspected cluster | Ebola | Five or more suspected cases in a week |
| Missing report | All | No weekly report received from a district |

## Data validation rules

| Type | Rule |
|---|---|
| Error | District not in the district list |
| Error | Disease not recognised |
| Error | Epidemiological week missing or not valid |
| Error | Report received before the end of its week |
| Error | Suspected, confirmed or deaths missing or not a number |
| Error | A count is negative |
| Error | More confirmed than suspected cases |
| Error | More positive results than tests |
| Error | More deaths than cases |
| Warning | Number of tests missing |
| Warning | Report received more than 3 days after the end of the week |
| Info | Report replaced by a later report for the same week |

## Database tables

`raw_reports`, `etl_files`, `reports_clean`, `reports_rejected`, `quality_rules`, `kpi_district_week`, `kpi_region_week`, `kpi_national_week`, `forecasts`, `alerts`, `sms_log`, `etl_runs`. The database file is `data/surveillance.sqlite`.

## About the simulated data

- 17 districts (the prefectures) grouped into 7 health regions. Populations and coordinates are **approximate** and only used for the simulation.
- COVID-19 follows two simulated waves (peaks in June and December 2020), highest in Bangui.
- Ebola has only scattered suspected cases, plus one **simulated** cluster of confirmed cases in Mbomou in September 2020 to show how critical alerts work. It does not describe any real event.
- The map uses OpenStreetMap tiles, so it needs an internet connection.

## Background

This project reproduces work done in 2020 as Data Manager & Analyst Consultant for the World Health Organization in the Central African Republic, supporting the Ministry of Health's Ebola and COVID-19 surveillance. The work covered data extraction, data validation and cleansing, predictive modelling, dashboard design, collaboration on GitHub, and publication-ready tables, maps and reports for senior officials.

## Contact

Edmond Dondon, Data Manager & Analyst, Central African Republic
GitHub: [dondonedmond82](https://github.com/dondonedmond82)
