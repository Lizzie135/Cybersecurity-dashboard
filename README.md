# Cyber Vulnerabilities Dashboard

**Author:** Elizabeth-Lynda Nartey

## Description
The Cyber Vulnerabilities Dashboard is a Shiny app that enables users to explore global cyber vulnerabilities using data from the National Vulnerability Database (NVD). The app visualizes trends in vulnerability impact scores, identifies high-risk countries, and provides statistical analysis tools for deeper insights.

The app is particularly useful for cybersecurity analysts, national security advisers, and researchers who need to monitor and understand patterns in cyber threats over time.

---

## Features
- **Introduction Tab:** Overview of the dataset, trends, and targeted industries.
- **Country Impact Scores:** Interactive world map showing mean impact scores by vendor country.
- **Part Impact Scores:** Boxplots and summary statistics of impact scores for Applications, Operating Systems, and Hardware.
- **Statistical Analysis:** Scatter plots, correlation analysis, ANOVA, and Tukey HSD post-hoc tests.
- **Data Table:** Interactive searchable table of all vulnerabilities in the dataset.

---

## Dataset
- **Source:** [National Vulnerability Database (NVD)](https://nvd.nist.gov/)
- **Timeframe:** 1988 – 2025
- **Key Variables:**  
  - `cve_id` – unique vulnerability identifier  
  - `vendor_country` – country of vendor (standardized)  
  - `year_published` – year vulnerability was published  
  - `part` – affected component (Application, Operating System, Hardware)  
  - `base_severity` – severity rating (Low, Medium, High)  
  - `impact_score` – quantitative measure of impact  
  - `exploitability_score` – likelihood of exploitation  
  - `vendor` – software/hardware vendor  
  - `product` – affected product  

---

## Installation

1. Clone the repository:

```bash
git clone <your-repo-url>
