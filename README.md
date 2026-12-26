# Marketing Attribution and Forecasting

Notebooks and scripts exploring how marketing spend drives sales. They cover Bayesian marketing mix modeling (MMM), causal inference, demand forecasting and coupon redemption.

This is a working collection of experiments, not a finished package. Several notebooks adapt official library examples to marketing data.

## Where to start

- **Bayesian MMM:** `MMM/PyMC/` builds models with PyMC and PyMC-Marketing. `MMM/PyMC/Time_Varying/` lets channel effects change over time.
- **Coupon redemption:** `Coupon_Redemption/Coupon_Redemption_Curves.ipynb` fits exponential decay curves to estimate how redemptions fall after issue.
- **Causal inference:** `Causal/` covers DoWhy, difference-in-differences and CausalImpact.

## Contents

| Folder | Topic | Main tools |
| --- | --- | --- |
| `MMM/` | Marketing mix models compared across libraries | PyMC, LightweightMMM, Robyn, Orbit |
| `Colab/` | MMM notebooks, including a Stan model with adstock and saturation | Stan, LightweightMMM |
| `Causal/` | Causal effects and counterfactuals | DoWhy, CausalImpact, PyMC |
| `Coupon_Redemption/` | Redemption decay curves | SciPy |
| `Demand_Forecast/`, `Promo_Forecast/` | Demand and promotion forecasting | Prophet, CatBoost, scikit-learn |
| `Prophet/`, `NeuralProphet/`, `TimeSeries/`, `forecast_tool/` | Time series forecasting | Prophet, NeuralProphet, statsmodels |
| `EDA/`, `Optimization/` | Data exploration and speed tests | pandas, SHAP |
| `GCP/`, `IRI/` | Cloud and LLM experiments | BigQuery, Azure OpenAI |

`Promo_Forecast/causallift-master/` is a copy of the open source CausalLift library and keeps its own license.

## Data

Client data and notebook outputs have been removed, and client names replaced with labels such as `client_a`. Notebooks that read those files will not run without your own data. Never commit API keys; load them from environment variables.

## Known issue

The printed R-squared values in three coupon notebooks are not reliable, because the total sum of squares is calculated incorrectly. The fitted curves are not affected. The notebooks are `Coupon_Redemption_Curves.ipynb` and `grocery_example.ipynb` in `Coupon_Redemption/`, and `client_c_Redemption_Curves.ipynb` in `Promo_Forecast/`.

**Stack:** Python, R, PyMC, Stan, Prophet, pandas
