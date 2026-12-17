Australia/New Zealand appdate

There are two scripts, a cleaning script (OTS cleaning script) and the app itself (AUZNZ_app). The cleaning script will be the main one that needs to change to add new data:

1. OTS cleaning script
Check Databricks availability: Connect using TradeDataTools::connect_databricks() and pull in the data. Line 114 needs to change to filter the new data by year.
Refresh files: Run the script and replace the expected Excel outputs in the agreed destination. This should happen automatically.
The UK_mass_imports dataframe is redundant, replaced by the quarterly updates.

2. AUZNZ_app
Trademap: New trademap data needs to be downloaded to replace the 'World of Beef' section. Lines 20 and 36 need to reflect the addition of a new year.
UK Beef: There is one filter on line 84 which needs changing
UK Beef production: New defra production data needs to be added in the same format and a filter on line 110 needs changing.
Prices: New prices data needs to be updated, all sources are listed in the publish app version under the graphs. However, these sources are probably outdated and should be replaced.



