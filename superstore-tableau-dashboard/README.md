# Superstore Sales & Marketing Performance Dashboard

**Tool:** Tableau

## Overview

An interactive Tableau dashboard suite built on retail superstore sales data, designed to give both executives and category-level stakeholders a view into performance across sales, profit, customers, and product lines. Built as a multi-dashboard workbook rather than a single static view, so different audiences can drill into what matters to them.

## What's in the workbook

- **Main Exec dashboard** — a high-level executive view combining KPIs (total revenue, total customers, total orders, total returns) with period-over-period change indicators
- **Customer Analysis Dashboard** — customer loyalty, cohort analysis, distinct customer counts and trends, delivery and shipping performance
- **Product Analysis dashboard** — sales and profit broken out by category, sub-category, region, and manufacturer, including profit ratio by geography
- **Title / landing page** — entry point tying the dashboards together
- Supporting analysis sheets covering discount-to-quantity correlation, a "what-if" scenario analysis view, running totals, and top/bottom-performing states

## Approach

- Structured the workbook around 80+ individual worksheets feeding into purpose-built dashboards, rather than one dense dashboard trying to answer every question at once
- Included a cohort analysis and customer loyalty view to separate one-time buyers from repeat customers
- Built a "what-if" analysis sheet so stakeholders can explore scenario changes rather than only seeing historical performance
- Used consistent KPI framing (with percentage change indicators) across dashboards so executives can scan for anomalies quickly

## Files

- `superstore_dashboard.twbx` — packaged Tableau workbook (open with Tableau Desktop or Tableau Public to explore interactively)

## Notes

This was completed as part of graduate coursework in business analytics.
