# Audit of Argentina's classification against the original archive

Date: 2026-11-11. The current classification ( `data/config/arg_lookups.xlsx` ) and the original file ( `ARG_Clasificaciones.xlsx` plus the CSV equivalences of the commit 92f1f15 and 06dfa61, identical to the copy in `refs/data/arg-cou/`, were searched for.

## Outcome

| Test | Outcome |
|---|---|
| Category and CPC group of each product: lookup vs original | Identical. Only new INDEC codes (715 CSCD since 2019, 651/652 since 2020) differ |
| ISIC category and section of each activity: lookup vs original (offer, usage and VA columns) | Identical. 29300 had the empty section ("-") only in the VA column |
| 2018 values: original base of ECLAC ( `refs/data/arg-db/ARG_SCN_BD_descriptivo.xlsx` ) vs current base, by pair of codes | The 7,954 output cells × activity, product transactions and VA by activity coincide (maximum difference 5e-7 thousand pesos) |
| Code for each row of the original base vs INDEC code at that position in the 2018 SUT | The 223 rows match: no position shift |
| Lookup names vs INDEC tags, 2018-2023 | They coincide, with the exception of the aliases of use (15120, 15130, 15140, 15200) and "PUBLIC" with the name in 2020 |
| Section ISIC vs ISIC Rev. 3 code range | An anomaly: 050 Fishing |

## Correction applied

**050 Fishing.** It was in section B ("Operation of mines and quarries", ISIC Rev. 4) and classified as Non-bioeconomics. In INDEC Rev. 3 ISIC, Section B is Fisheries, suggesting that the letter was moved between revisions without reallocating the activity. 100% of its production is the product 041/042/049 (fish), classified as Bioeconomy. It is now in Section A and in Bioeconomics.

Effect on bioeconomic added value:

| Year | By activities | By intermediate consumption |
|---|---|---|
| 2018 | 10.9% → 11.3% | 12.3% → 12.4% |
| 2023 | 12.5% → 12.8% | 14.4% → 14.5% |

With the correction, the activity method exceeds the intermediate consumption method in 2020 and 2021. Previously, only in 2021, the texts comparing the two methods are now calculated from the data.

## Cases pending decision (not corrections)

Activities whose category differs from their main product in 2023:

| Activity | Category | Main output (participation) | Product category |
|---|---|---|---|
| 016 Agricultural constructions | Bioeconomy | 540 CA Construction (61%) | Out. |
| 222 Printing | Out. | 326 Registration books (34%) | Partial |
| 2411 Compressed gases and basic organic chemicals | Out. | 341 Basic organic chemicals (33%) | Partial |
| 292 Special purpose machinery | Out. | 441 Agricultural machinery (81%) | Partial |
| 37/38 Recycling, repair | Partial | 871/2/3 Maintenance (44%) | Out. |
| 41 Water | Partial | 692 H Water distribution (77 %) | Out. |
| 552 Restaurants | Partial | 632 Food supply (96%) | Out. |
| 900 Waste | Partial | 940 Sewage (100 %) | Out. |

Other points:

- 692 H (water distribution to households) is Outside the bioeconomy and 692 R (to the rest) is partial.
- **Solved:** electricity, gas and water distribution products (6911 H, 6912 H,6911R/6912R, 692 H, 692 R) went from the CPC group "Other services" to "Basic services", with 171 Electric power. 940 Sewage is still in "Other services".
