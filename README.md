# Taiwan Residential Care Analysis

臺灣老人住宿型照顧機構使用情形與區域差異分析

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-Interactive-blue)
![GitHub Pages](https://img.shields.io/badge/GitHub%20Pages-Deployed-222222?logo=github)

## Introduction

This project is a final project for the Health Care Data Processing course at National Taipei University of Nursing and Health Sciences (NTUNHS).

The project uses 2024 government open data to analyze the occupancy rates, regional differences, and facility types of residential care facilities for older adults in Taiwan.

## Live Demo

https://reina1826.github.io/taiwan-residential-care/

No R installation is required. The application runs directly in the browser using Shinylive and WebR.

## Research Questions

- **Q1:** Distribution of capacity, residents, and occupancy rates by region.
- **Q2:** Differences in occupancy rates between counties and cities.
- **Q3:** Differences in occupancy rates between facility types and regions.

## Tech Stack

| Technology | Usage |
|---|---|
| R | Data processing and analysis |
| RStudio | Development environment |
| ggplot2 | Data visualization |
| tidyr | Data transformation |
| Shiny | Interactive web application |
| bslib | UI and Bootstrap theme |
| Cairo PNG | Cross-browser chart rendering |
| Shinylive | Static Shiny application export |
| WebR | Running R in the browser |
| GitHub Pages | Website hosting |

## Features

- Interactive charts and data selection.
- Regional and county-level comparison.
- Facility type filtering.
- Responsive web design (RWD).
- Horizontal chart scrolling on mobile devices.
- Dynamic chart height.
- Cairo PNG rendering for Safari and WebKit compatibility.

## Project Structure

```
taiwan-residential-care/
├── app.R
├── data/
│   ├── Q1_summary.csv
│   ├── Q2_county_summary_2024.csv
│   ├── Q3_region_type_summary_2024.csv
│   └── Q3_type_summary_2024.csv
├── docs/
├── taiwan-residential-care.Rproj
└── README.md
```

## Run Locally

Install required R packages.

```r
install.packages(c(
  "shiny",
  "ggplot2",
  "tidyr",
  "bslib",
  "shinylive",
  "httpuv"
))
```

Run the Shiny application.

```r
shiny::runApp()
```

## Static Export

Export the application to the docs directory.

```r
shinylive::export(
  appdir = ".",
  destdir = "docs"
)
```

Test the exported website locally.

```r
httpuv::runStaticServer("docs", port = 8008)
```

Open http://127.0.0.1:8008/ in a browser.

The website is deployed using GitHub Pages from the main branch and the /docs directory.

## Browser Compatibility

The original renderPlot() implementation had chart display issues on Safari and WebKit.

This project uses Cairo PNG, renderImage(), and imageOutput() instead, while keeping the reactive chart functionality.

## Data Source

- [6-5-2 老人長期照護、養護及安養機構](https://data.gov.tw/dataset/6505)
- Source: Taiwan Government Open Data
- Data year: 2024

### Research Scope

Included facility types:

- Long-term care
- Nursing care
- Dementia care

Retirement homes and elderly apartments are excluded.

Occupancy rate is calculated as:

```
Occupancy Rate (%) = Residents / Capacity × 100
```

## License

No license has been specified.

## Browser Testing

| Platform | Browser | Result |
|---|---|---|
| macOS | Chrome | Pass |
| macOS | Safari | Pass |
| iOS | Safari | Pass |
| iOS | Brave | Pass |
| Android | Chrome | Pass |

## Known Issues

- The first load may take some time because WebR needs to initialize.
- Large number labels may look crowded on narrow screens.
- Charts can be scrolled horizontally on mobile devices.
- Use the original website URL without extra query parameters.
