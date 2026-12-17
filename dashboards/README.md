# Tableau and Power BI dashboards

Every ETL run writes the indicator tables as CSV files to `data/exports/`:

| File | One row per | Main columns |
|---|---|---|
| `kpi_district_week.csv` | district, disease, week | `cases`, `deaths`, `incidence_100k`, `cum_cases`, `attack_rate_100k`, `cfr`, `positivity`, `reported`, `timely`, `lat`, `lon` |
| `kpi_region_week.csv` | region, disease, week | `cases`, `deaths`, `incidence_100k`, `completeness`, `timeliness` |
| `kpi_national_week.csv` | disease, week | same as region |
| `forecasts.csv` | district (or National), future week | `forecast`, `lower`, `upper`, `threshold_cases`, `at_risk` |

The full database is in `data/surveillance.sqlite` (tables listed in the main README).

## Power BI

1. **Get data → Text/CSV**, choose `data/exports/kpi_district_week.csv` (repeat for the other files).
2. Set `week_start` to **Date** and `lat` / `lon` to **Latitude** / **Longitude** (Column tools → Data category).
3. Suggested pages:
   - *Overview*: cards for `cases`, `deaths` and `cfr`, filtered on the latest `week_start`; a stacked column chart of `cases` by `week_start` and `region`.
   - *Map*: a Map visual with `lat` / `lon`, bubble size `cases`, tooltip `district`.
   - *Data quality*: a matrix of `district` × `epi_week_label` coloured by `reported` / `timely`.
4. **Refresh** after each ETL run. For automatic refresh, publish the report and use the on-premises data gateway pointed at the `data/exports` folder.

## Tableau

1. **Connect → Text file**, open `data/exports/kpi_district_week.csv`, and add the region and national files as separate data sources.
2. Set `lat` / `lon` geographic roles to **Latitude** / **Longitude**.
3. Build the same three views as above (epidemic curve, bubble map, completeness heat map) and combine them in a dashboard.
4. Use **Data → Refresh** (or a scheduled extract refresh on Tableau Server) after each ETL run.

Save your workbook (`.twbx`) and report (`.pbix`) in this folder so they are versioned with the project.
