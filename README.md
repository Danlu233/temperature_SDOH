# Code and sample data for “Modification of temperature–morbidity associations by social determinants of health.”

This GitHub repository contains sample code and data for the paper entitled “Modification of temperature–morbidity associations by social determinants of health,” published in PNAS. The example is limited to Arizona (AZ) and includes patients with a Z code in the POVERTY category and their matched patients.

Data use restrictions prevent us from sharing the original health records. For this example, we randomly shuffled the case indicator across dates within each case-crossover stratum (ID). Each stratum retains one case date (case_shuffle = 1) and three or four control dates (case_shuffle = 0).

The sample data are provided solely to demonstrate the analytical workflow. The shuffled case indicator does not reliably identify the original event date. Therefore, estimates obtained from this example cannot reproduce the results reported in the paper and should not be interpreted as evidence of a health effect.

The code fits a distributed lag nonlinear model (DLNM) using conditional logistic regression. It compares temperatures on case and control dates within each stratum and accounts for exposure on the same day and the two preceding days (lags 0–2). The model adjusts for dew point temperature, day of year, and holiday status.
