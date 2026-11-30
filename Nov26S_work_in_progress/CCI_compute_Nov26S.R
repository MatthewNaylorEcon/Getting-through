#############################################################################################################.
### CCI_compute_Nov26S.R: compute the CCI (November 2026 work-in-progress version) on your own texts.
### 1. Install the packages once:  install.packages(c("quanteda", "dplyr", "tidyr", "stringr"))
### 2. Set the working directory to this folder (it holds CCI_functions_Nov26S.R and jargon_dictionary_Nov26S.Rda).
### 3. Put your texts in a character vector; one element per document.
#############################################################################################################.

setwd("~/Getting-through/Nov26S_work_in_progress")   # edit to where you saved this folder

source("CCI_functions_Nov26S.R")
dict <- load_Nov26S("jargon_dictionary_Nov26S.Rda")

## Example: the Bank of England's Monetary Policy Summaries, 2015 Q3 to 2023 Q2 (the file in the repository's root folder).
load("../MPS_text_15Q3_23Q2.Rda")
texts <- MPS_text_15Q3_23Q2$text
ids   <- format(MPS_text_15Q3_23Q2$Quarter)   # "2015 Q3", ... (the Quarter column is a zoo::yearqtr)

CCI_df <- cci_Nov26S(texts, doc_id = ids, dict = dict)
CCI_df[, c("doc_id", "Wi", "PoJ", "PoJ_w", "PoJstar", "n_topics", "Phi_d", "CCI")]

## Check against the values used in the paper (same texts, same code): every difference should be zero.
expected <- read.csv("check_MPS_15Q3_23Q2_Nov26S.csv")
stopifnot(max(abs(CCI_df$CCI - expected$CCI)) < 1e-8)

## Your own texts:
# my_texts <- c("First document ...", "Second document ...")
# cci_Nov26S(my_texts, dict = dict)
