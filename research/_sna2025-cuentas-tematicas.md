# SNA 2025, Chapter 38: Thematic and Extended Accounts

Summary of research to decide the designations of the bioeconomic classification of Argentina. Source: *2025 SNA, Chapter 38: Thematic and Extended Accounts*, draft V11, 13 pages, paragraphs 38.1 to 38.44 (<https://unstats.un.org/unsd/nationalaccount/SNAUpdate/2025/2025SNA_CH38_V11.pdf>). Local copy, outside the repository: `refs/sna2025/2025SNA_CH38_V11.pdf`.

## What changes with respect to the 2008 SNA

- **Satellite accounts change their names.** "Thematic and extended accounts (formerly known as satellite accounts)" ( 38.2 ).
  - **Thematic accounts:** reorder or disaggregate what is already in the central framework.
  - **Extended accounts** extend or modify the frontier of production, consumption or assets ( 38.6 to 38.14 ).
  - A bioeconomy account built with the SUT, without changing borders, is a **thematic account**.
- **The organizing concept is the "key activity" (key activity),** a group of industries and products of interest ( 38.21 and 38.22). It can take industries from different sections of the ISIC and products from different parts of the CPC.
- **There are no "characteristic" or "connected" categories.** The chapter does not use "charitable products", "connected products" or any fixed third category, and does not mention the bioeconomy. Those terms come from the 2008 SNA (chapter 29) and the tourism satellite account, where "connected" is a concept of demand.

## How it defines the scope

- **A precise boundary** of the key activity must be defined before compiling ( 38.29 ).
- **Industries (columns):** "Identify the industry columns of the supply and use tables that are within the bangs, or partly within the bursts, of the key activity." Columns that "straddle the foundation" must be broken down to separate the part that is within the scope (38.32 i).
- **Products (rows):** disaggregate "the rows... that cover the key products produced by, or used in, the key activity, including the relevant parts of rows that straddle the product boundary" ( 38.32 ii).
- **Secondary production:** "Special aggregations of products in a key activity thematic account may include relevant secondary or legal outputs of industries which primary product is out-of-scope" ( 38.24 ). This supports classifying products and activities separately, which is the center of the Vargas et al. method (2022).
- **Five possible dimensions for alternative aggregations:** purpose of expenditure, product characteristics, user, producer and transaction characteristics ( 38.24 ). Bioeconomy uses the second, product features: biological origin.
- **Terminology:** should clearly distinguish alternative concepts from NSA standards ( 38.14 ).
- **Recommended complementary indicators:** fixed capital, physical indicators, prices and volumes, employment and emissions ( 38.33 to 38.35 ).

## Correspondence with our three categories

| Current Category | Concept of the SNA 2025 | Observation |
|---|---|---|
| Bioeconomy | Within the frontier of key activity | All content is of biological origin |
| Widespread bioeconomy | Partially within the border ("partly within The Bunds", "straddle the boundary") | The SNA 2025 asks to disaggregate these rows and columns. With the detail of the INDEC SUT it is not possible, so they remain as a category of their own |
| Non-bioeconomy | Outside the border ("out-of-scope") | |

The SNA 2025 does not set names in Spanish for these categories; those in the table are a translation of their own. It is necessary to verify whether there is an official Spanish version of the SNA 2025 before fixing the terminology.

## Decision (2026-11-11)

No official Spanish translation of SNA 2025 was found. These denominations are adopted, with the same codes 1, 2 and 3:

| Code | Category | Method 2022 (ECLAC) |
|---|---|---|
| 1 | Bioeconomy | Characteristics of the bioeconomy |
| 2 | Partial bioeconomy | Of extended characteristics |
| 3 | Outside the bioeconomy | Not characteristic |

The names live only on the `categorias` sheet of `data/config/arg_lookups.xlsx`, and `scripts/categorias.R` load them for all scripts. "Satellite Account" moves to "theme account" throughout the site, except in the titles of previous publications.
