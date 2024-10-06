{
 "nbformat": 4,
 "nbformat_minor": 0,
 "metadata": {
  "kernelspec": {
   "name": "ir",
   "display_name": "R"
  },
  "language_info": {
   "name": "R"
  }
 },
 "cells": [
  {
   "cell_type": "code",
   "source": [
    "################## Dataset Construction ################\n",
    "### This data was created from the Amazon client_b & Nature's Path\n",
    "### It was selected down to either just kind or just another client,\n",
    "### Then the date column was renamed to 'ds' and the sales column to 'y'\n",
    "\n",
    "install.packages('prophet')\n",
    "install.packages('timeDate')\n",
    "install.packages('dplyr')\n",
    "install.packages('lubridate')\n",
    "\n",
    "library('prophet')\n",
    "library('dplyr')\n",
    "library('lubridate')\n",
    "library('ggplot2')"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "code",
   "source": [
    "df <- read.csv('/content/client_b_prophet.csv')"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "code",
   "source": [
    "# # to run prophet, there needs to be only two columns: ds, which is \n",
    "# # formatted in YYYY-MM-DD format, and y, which is usually sales\n",
    "# # for the model to be working correctly, date needs to be sorted in\n",
    "# # descending order, then converted to POSIXct format. setting the\n",
    "# # starting date, or origin, is absolutely necessary\n",
    "# # all other columns can be dropped, nor need to be pivoted\n",
    "\n",
    "# # I ordered the file in advance, but the conversion to POSIXct is crucial\n",
    "df <- df[order(df$ds),] # orders the df$ds column in ascending order\n",
    "df$ds <- as.POSIXct(df$ds,\"%Y-%m-%d\", tz = \"UTC\", origin=\"2018-06-03\")"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "markdown",
   "source": [
    "# New Section"
   ],
   "metadata": {}
  },
  {
   "cell_type": "code",
   "source": [
    "## I split up the files for testing, training, and holidays\n",
    "df <- subset(df, ds > '2020-02-28' & ds < '2022-05-22')\n",
    "df_train <- subset(df, ds > '2020-03-01' & ds < '2022-02-27')\n",
    "df_test <- subset(df, ds > '2022-02-28' & ds < '2022-05-22')\n",
    "\n",
    "prophet_holidays <- read.csv('/content/prophet_holidays.csv')\n",
    "prophet_holidays <- prophet_holidays[prophet_holidays$country == 'US', ]"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "code",
   "source": [
    "m <- prophet(\n",
    "    df_train,\n",
    "    growth = \"linear\",\n",
    "    # changepoints = NULL,\n",
    "    # n.changepoints = 25,\n",
    "    changepoint.range = 0.8,\n",
    "    yearly.seasonality = TRUE, \n",
    "    weekly.seasonality = TRUE, \n",
    "    daily.seasonality = FALSE,\n",
    "    holidays = prophet_holidays,\n",
    "    seasonality.mode = \"additive\", \n",
    "    seasonality.prior.scale = 10, \n",
    "    holidays.prior.scale = 10, \n",
    "    changepoint.prior.scale = .5,\n",
    "    mcmc.samples = 800, \n",
    "    interval.width = .20, \n",
    "    uncertainty.samples = 200,\n",
    "    fit = TRUE\n",
    ")\n"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "code",
   "source": [
    "# # The following process creates a dataframe for a \n",
    "# # forecast to be added to\n",
    "# # note that both number of periods and length of\n",
    "# # intervals can be see and should be consistent throughout\n",
    "\n",
    "future <- make_future_dataframe(m, periods = 12, freq = 'week')\n",
    "forecast <- predict(m, future)\n",
    "\n",
    "fcst <- predict(m, future)\n",
    "plot(m, fcst)\n",
    "\n",
    "# plots trend, holidays, seasonality, if those are included\n",
    "prophet_plot_components(m, forecast)\n",
    "\n",
    "# this plots the third argument from FCST, in this case 'trend'\n",
    "plot_forecast_component(m, fcst, 'trend', uncertainty = TRUE, \n",
    "                        plot_cap = FALSE)\n",
    "\n",
    "# a ggplot that provides the forecast, actual value,\n",
    "# and a slider to see the forecast and actual values\n",
    "dyplot.prophet(m, fcst, uncertainty = TRUE)\n",
    "\n",
    "# creates lines to overlay significant changes in the forecast plot\n",
    "plot(m, fcst) + add_changepoints_to_plot(m)"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "code",
   "source": [
    "# the following functions cross-validate\n",
    "# and provide the RMSE stat, among others\n",
    "cv <-cross_validation(m, 7, 'weeks', period = 12, initial = NULL, \n",
    "                      cutoffs = NULL)\n",
    "df.cv <- performance_metrics(cv)\n",
    "head(df.cv)\n",
    "# this plots a performance metric, in this case RMSE, over the forecast horizon\n",
    "plot_cross_validation_metric(cv, metric = 'rmse', rolling_window = .1)\n",
    "plot_cross_validation_metric(cv, metric = 'mape', rolling_window = .1)\n",
    "plot_cross_validation_metric(cv, metric = 'smape', rolling_window = .1)\n",
    "\n",
    "# calculates a variet of statistics to estimate model quality, including \n",
    "# mse, rmse, mae, mape, mdape, smape, coverage\n",
    "pred_sample = predictive_samples(m, df_train)\n",
    "twelve_wk_RMSE = sqrt(mean((pred_sample$trend-pred_sample$yhat)^2))\n",
    "#### Creates two 12 week windows from the predicted and actual values\n",
    "#### to be used to plot against each other and create more metrics\n",
    "fcst_12 <- subset(fcst, ds > '2022-02-28' & ds < '2022-05-22')\n",
    "fcst_12 <- fcst_12[,c('ds', 'yhat', 'yhat_lower', 'yhat_upper')]\n",
    "names(fcst_12)[2] <- \"y\"\n",
    "fcst_12$y_obs <- df_test$y"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  },
  {
   "cell_type": "code",
   "source": [
    "# plot of y_hat, y_hat_upper, y_hat_lower, and observed against each other\n",
    "matplot(fcst_12$ds, fcst_12, type = c(\"l\"), lty = 1, lwd = 2,\n",
    "        pch = 1, col = 2:5, xlab = 'Time', ylab = 'Predicted Revenue', \n",
    "        axes = FALSE,)\n",
    "leg.txt <- c(\"Observed\", \"Predicted\", \"Pred. Lower Bound\", \"Pred. Upper Bound\")\n",
    "legend('top', leg.txt, bg = \"gray90\", col=2:5, pch=1)\n",
    "axis(1, fcst_12$ds, format(fcst_12$ds, \"%b %d\"), cex.axis = .7)\n",
    "box()\n",
    "print('RMSE for the last twelve weeks:')\n",
    "print(twelve_wk_RMSE)\n",
    "# this section records the statistics for the chart\n",
    "\n",
    "# RSS - a measure that subtracts the predicted value from the model\n",
    "# from the observed and squares their difference, then sums all of the\n",
    "# total differences\n",
    "\n",
    "# RSME - is an excellent measure that minimizes deviations or residuals, but\n",
    "# is sensitive to outliers\n",
    "\n",
    "# RSME_12 - We performed the RMSE calculation for the last twelve weeks\n",
    "# of the predictions against the actuals\n",
    "\n",
    "# MAPE - an intuitive diagnostic that is often used for ML, typically\n",
    "# used for forecasting accuracy. There are some issues with its interpretation,\n",
    "# namely it's unusual behavior nearer zero\n",
    "\n",
    "# SMAPE - a relative of MAPE, it is based on on percentages away in error.\n",
    "# it does not deal well with some asymmetric data"
   ],
   "metadata": {},
   "execution_count": null,
   "outputs": []
  }
 ]
}
