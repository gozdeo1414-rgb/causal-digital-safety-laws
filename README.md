# Do Online Safety Laws Drive Users to VPNs? A Causal Analysis of the UK Online Safety Act

## Executive Summary & Key Findings
In July 2025, strict age-verification and child-safety enforcement rules under the **UK Online Safety Act** came into effect. Using a **Two-Way Fixed Effects Difference-in-Differences (DiD)**, **Event Study**, and **Synthetic Control** framework comparing the United Kingdom (`GB`) against European peers without concurrent mandates (`DE`, `FR`, `IE`), this investigation uncovers a statistically significant behavioral shift:

* **Causal Surge in VPN Interest:** Following the July 2025 enforcement, Google search interest for `"VPN"` in the UK rose by **+7.43 index points** (p = 0.017) under a Two-Way Fixed Effects DiD specification, and by **+15.42 index points** relative to a weighted **Synthetic UK** counterfactual.
* **Immediate Shock & Sustained Elevation:** Dynamic event-study estimates show an immediate spike in Month 0 (July 2025) followed by a persistently higher baseline compared to pre-enforcement levels.
* **Robustness & Placebo Validation:** Pre-treatment trends across treatment and control units satisfy the parallel trends assumption. A **placebo test** assigned six months prior (January 2025) yields a statistically null effect (-1.33 points, p = 0.704), confirming that the surge is driven by the regulatory intervention rather than seasonal noise.

---

## Visual Evidence

### 1. Observed UK vs. Synthetic Control Counterfactual
![UK vs Synthetic Control](visuals/01_uk_vpn_editorial_main.png)

### 2. Dynamic Event Study Estimates
![Event Study](visuals/02_uk_vpn_editorial_event_study.png)

### 3. Country-by-Country Small Multiples
![Country Small Multiples](visuals/03_country_small_multiples.png)

---

## Methodology & Identification Strategy

To isolate the causal effect of the UK regulatory shock from broader European digital trends (such as the simultaneous EU-wide search spike in February 2026), we estimate:

$$Y_{it} = \alpha_i + \lambda_t + \beta (\text{UK}_i \times \text{Post}_t) + \epsilon_{it}$$

* **Treatment Unit:** United Kingdom (`GB`)
* **Control Pool:** Germany (`DE`), France (`FR`), Ireland (`IE`)
* **Intervention Date:** July 2025 (`2025-07-01`)
* **Data Source:** Google Trends monthly search interest (`0–100` normalized scale, September 2024 – July 2026).

---

## Limitations & Journalistic Caveats
* **Search Intent vs. Active Subscriptions:** Google Trends captures relative search attention rather than verified VPN downloads or paid subscriptions.
* **Within-Country Normalization:** Because Google Trends normalizes each country's series independently (`0–100`), estimated effects reflect shifts in relative domestic search intensity rather than raw user counts.

---

## Repository Structure
```text
├── data/
│   ├── raw/          # Unmodified CSV exports from Google Trends
│   └── processed/    # Cleaned panel dataset (panel_vpn_verisi.csv)
├── scripts/
│   ├── 01_veri_cekme.R                              # Data ingestion and panel construction
│   ├── 02_nedensel_analiz.R                         # Two-Way Fixed Effects DiD model
│   ├── 03_saglamlik_testleri.R                      # Placebo test & Event Study estimation
│   ├── 04_editoryel_grafikler_ve_sentetik_kontrol.R # Synthetic Control & editorial plots
│   ├── 05_ulke_karsilastirma_paneli.R               # 4-country small multiples visualization
│   └── 06_final_grafikler_duzeltme.R                # Publication-ready English typography & layout
└── visuals/          # Publication-ready PNG charts
```

## Reproducibility
All scripts are implemented in **Base R** with zero external binary dependencies to guarantee full cross-platform reproducibility.
 
