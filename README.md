# Time-Series

This repository is a part of a Time Series Analysis class project. The project looks at Lesotho Wool Trade data from 2010 to 2025, specifically the net weight (in kg) of the wool exported from Lesotho during this time. Our objective for the project is to understand the patterns of the Lesotho Wool Trade and to forecast the future net weight of wool exported from the country per month.

During this analysis of the Lesotho data the original time series plot, the ACF, PACF, and EACF were looked at to analyze the staionarity of the data. Then differencing and seasonal differencing were taken, as well as a log transform to take care of the non-constant mean and variance. From this, several models were fitted to the data and were compared using AIC and BIC. Assumptions of the candidate models were checked through various tests, including the Ljung-Box test.

After these steps, the best-fitting candidate model was selected. It was then used to forcast the net weight (in kg) of exported wool from Lesotho over the next two years.

The full project report can be viewed in the STA 567 project pdf and the final code used for the report write-up is in the TS Project Final Code R script.
