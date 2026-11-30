# The Conceptual Complexity Index (CCI): November 2026 version, work in progress

This folder holds the current, work-in-progress version of the CCI from McMahon and Naylor, *Getting Through: Communicating Complex Information*. The publicly available version of the paper (Bank of England Staff Working Paper 1,047; CEPR Discussion Paper 18,357) uses the earlier index and dictionary in the repository's root folder. A new version of the paper, which uses the index in this folder, is in preparation and not yet public. See "What may still change" below.

The files in the repository's root folder (`CCI_functions_Mar26.R`, `jargon_dictionary_Mar26.Rda`) are the Working Paper's version and are unchanged.

## What the index measures

The CCI scores a text for the conceptual complexity of its language: how much specialised knowledge a reader needs to understand it, as distinct from how long its words and sentences are (syntactic complexity, measured by Flesch–Kincaid and similar formulas). It is built from a dictionary of economics terms, each assigned to one of ten topics and to one of two tiers, and has four features:

1. **Proportion of jargon:** the share of the text's words that are dictionary terms.
2. **Degree of specialisation:** terms that an introductory textbook's glossary or index lists ("basic") count half as much as specialised terms (weight λ = 0.5).
3. **Breadth within a topic:** within each topic, using many distinct terms counts for more than repeating one (parameter α = 2).
4. **Number of topics:** jargon spread over more topics counts for more than the same jargon in one topic (parameter v = 90).

The index is reported on a 0–100 scale. For reference (averages by text type, from the version of the paper in preparation): UK Budget speeches 6.4; Simple Wikipedia economics articles 8.2; *The Economist* on monetary policy 13.6; the St Louis Fed's *Page One Economics* essays 21.7; *AER* abstracts 22.5; macroeconomics textbooks from about 20–24 (introductory) through 28–36 (intermediate) to 42–51 (graduate). The Bank of England's Monetary Policy Summaries in the example below score mostly between 20 and 30.

## Files

| File | What it is |
|---|---|
| `CCI_functions_Nov26S.R` | The function. `load_Nov26S()` reads the dictionary; `cci_Nov26S(texts, dict = d)` scores a character vector of texts, one row per text. |
| `jargon_dictionary_Nov26S.Rda` | The dictionary in the form the function reads: 5,236 stemmed terms with their topics and tiers, plus a short list of guards (common words that share a stem with a term but are not it). |
| `dictionary_Nov26S.csv` | The same dictionary as a readable table: term, stem, topic code, topic name, tier (`basic` or `specialised`). |
| `CCI_compute_Nov26S.R` | A worked example on the Bank of England's Monetary Policy Summaries (the `MPS_text_15Q3_23Q2.Rda` file in the root folder), with a check against stored values. |
| `check_MPS_15Q3_23Q2_Nov26S.csv` | The scores the function gives on those 32 texts, for the check. |

## How to use it

```r
install.packages(c("quanteda", "dplyr", "tidyr", "stringr"))   # once
source("CCI_functions_Nov26S.R")
d <- load_Nov26S("jargon_dictionary_Nov26S.Rda")
cci_Nov26S(c("First document ...", "Second document ..."), dict = d)
```

The output has one row per text: `Wi` (words), `Wj_raw` (jargon words), `PoJ` (Feature 1, per cent), `PoJ_w` (Feature 2), `PoJstar` (Feature 3), `n_topics` and `Phi_d` (Feature 4), `CCI`, and `jargon` (the terms found, as stems). Texts of a few hundred words or more give the most stable scores; very short texts have few terms and few topics.

The dictionary is built for economics and macroeconomic policy. The method applies to any field with its own dictionary; the function takes the dictionary as an argument.

## What may still change

- **The parameters** λ = 0.5, α = 2 and v = 90 are calibrated. A survey in which readers judge which of two passages is harder is designed and will estimate λ and α; those estimates will then replace the calibration. Rankings of texts are robust to the calibration; levels may move by a few points.
- **The dictionary** was built in November 2026 by a staged, reproducible procedure (published glossaries and indexes, terms mined from a corpus of central bank and economics texts and coded against the glossary dictionary, author confirmation). A small number of terms may still be added or removed before the new version of the paper is final.
- The Working Paper describes the earlier index (three features; the dictionary in the root folder). A description of this version will appear with the new version of the paper. The online calculator at the project page also still runs the earlier version.

## Citation

McMahon, M. and M. Naylor, "Getting Through: Communicating Complex Information", Bank of England Staff Working Paper No. 1,047 (2023); CEPR Discussion Paper 18,357. If you use this folder's version, please say so ("November 2026 work-in-progress version of the CCI, github.com/MatthewNaylorEcon/Getting-through"); a new version of the paper describing it is in preparation.

Please cite the paper if you use the index, and let us know what you use it for: we are keen to hear.

Matthew Naylor, matthew_naylor@outlook.com
