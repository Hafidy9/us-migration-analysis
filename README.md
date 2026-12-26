# U.S. Interstate Migration Analysis

University of Washington — GEOG 456 | August 2026

[Project summary (PDF)](https://hafidy9.github.io/US_Migration_Analysis_Hafid_Yassin.pdf) · [Portfolio](https://hafidy9.github.io)

## Research question

How do migration gains and losses differ among states and education groups in the United States?

## Methods

- Prepared IPUMS USA ACS 2023 data (previous-year migration, 2022–23).
- Identified interstate movers and used person weights to summarize origin-to-destination flows.
- Calculated inflow, outflow, net migration (inflow − outflow), and efficiency (100 × net migration / total movement).
- Compared four education groups for people aged 25 and older.
- Joined state summaries to spatial boundaries and mapped results with R, sf, and ggplot2.

## Results

Texas and Florida showed substantial net migration gains; California and New York showed net losses. Migration efficiency contextualizes net movement by the total volume of migration. Education-group results were compared separately.

![State migration map](https://hafidy9.github.io/migration.webp)

## Code and reproducibility

`state_migration.R` contains the state-level code extracted from the original rendered coursework. The original data extract and course shapefile are not redistributed. To reproduce it, obtain an authorized IPUMS USA 2023 ACS extract containing AGE, STATEFIP, MIGPLAC1, PERWT and EDUCD and its corresponding DDI XML, plus compatible state boundaries. The script expects `data/usa_00002.xml` and the course state shapefile under `Shapefiles/states_moveAKHI2`; adapt paths to your own files. Required R packages: ipumsr, tidyverse, gt, here, scales, sf.

County-level analysis is excluded because the county shapefile was missing in the original rendering. No claim of completed county mapping is made. The script retains the original methods and has not been rerun without those inputs.

Data attribution: IPUMS USA, ACS 2023. See [IPUMS USA](https://usa.ipums.org/usa/) for data access and citation terms.
