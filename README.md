------------------------------------------------------------------------

title: “RetailForecastR” output: github_document —

## Turning Retail Data into Business Insights

RetailForecastR is an R package developed to support retail sales
analysis and forecasting. The package transforms raw sales data into
meaningful business insights by providing a complete analytical
workflow, from data validation and cleaning to management reporting and
sales forecasting.

The project was developed using the Store Sales dataset from Kaggle and
focuses on helping analysts better understand sales performance across
stores, product categories and time periods.

## Authors

- Agata Delibes-Kozicka
- Valentina Tortosa
- Ala Sabała

## Business Motivation

Retail businesses generate large amounts of transactional data every
day. However, raw data alone does not support decision-making. Managers
need tools that can identify trends, evaluate promotion effectiveness,
compare store performance and estimate future demand. RetailForecastR
was designed to address these challenges through an easy-to-use set of
analytical functions tailored to retail sales time series.

## Dataset

This project uses the **Store Sales - Time Series Forecasting** dataset
available on Kaggle:

<https://www.kaggle.com/competitions/store-sales-time-series-forecasting>

The analysis is based on three datasets:

- `train.csv`
- `stores.csv`
- `holidays_events.csv`

The data contains daily sales information, store characteristics,
promotional activity and holiday events across multiple retail
locations.

## Key Capabilities

With RetailForecastR, users can:

- Load and integrate retail sales datasets
- Validate data quality and identify inconsistencies
- Clean and prepare data for analysis
- Calculate key business metrics and KPIs
- Visualise sales trends and promotion effects
- Compare stores, cities and product categories
- Generate management-ready summaries
- Forecast future sales using ARIMA and Prophet models

## Example Workflow

``` r
source("inst/workflow.r")

podsumowanie$najlepszy_sklep

prognoza <- create_prognosis(
  df_clean,
  store_nbr_filter = 1,
  family_filter = "GROCERY I",
  h = 60,
  use_prophet = TRUE
)
```

The workflow demonstrates the complete analytical process:

1.  Loading sales data
2.  Validating data quality
3.  Cleaning and preparing data
4.  Calculating business metrics
5.  Creating visualisations
6.  Performing filtered analyses
7.  Generating management summaries
8.  Forecasting future sales

## Forecasting Approach

RetailForecastR implements two forecasting methodologies:

- **ARIMA** – a classical statistical approach for time series
  forecasting
- **Prophet** – a forecasting framework developed by Meta that captures
  trend and seasonality patterns

Using both approaches allows analysts to compare forecasting results and
better understand future sales behaviour.

## Example Business Questions

The package helps answer questions such as:

- Which stores generate the highest sales?
- Which product categories are growing the fastest?
- How effective are promotions?
- Are there seasonal sales patterns?
- Which stores are improving or declining?
- What are the expected sales trends in the coming weeks?

## Project Structure

``` text
RetailForecastR/
├── R/
├── man/
├── inst/
│   ├── extdata/
│   └── workflow.r
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
├── README.Rmd
└── README.md
```

## License

MIT License
