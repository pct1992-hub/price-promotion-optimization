#!/bin/sh
# Rebuild every result from the raw package data. Run from the project folder: sh run_all.sh
set -e
for step in 01_export_data 02_check_data 03_clean_data 04_fit_demand 05_plan_inputs 06_promotions 07_recommend_prices 08_uncertainty 09_fixed_cases 10_app_cases; do
  echo "r/$step.R"; Rscript "r/$step.R" > /dev/null
done
for step in 02_check_data 04_fit_demand 05_plan_inputs 06_promotions 07_recommend_prices 08_uncertainty; do
  echo "python/$step.py"; python3 "python/$step.py" > /dev/null
done
Rscript tests/test_plan.R; Rscript tests/test_app.R; python3 -m pytest tests -q; python3 comparison/compare_versions.py
