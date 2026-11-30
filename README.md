This repository computes the Conceptual Complexity Index (CCI) developed in 'Getting through: communicating complex information' (McMahon and Naylor), Bank of England Staff Working Paper 1,047 and CEPR Discussion Paper 18,357.

**Current version (November 2026, work in progress): see the folder `Nov26S_work_in_progress/` and its README.** It holds the code and the dictionary of a new version of the paper that is in preparation and not yet public: a rebuilt dictionary of 5,236 terms and a fourth feature of the index (the degree of specialisation of the jargon). The Working Paper uses the earlier files below. Users wanting the current measure should start with the folder.

The files below are the earlier version, as in the Working Paper, and are kept unchanged.

Instructions (earlier version):

Save all files / scripts / dataframes in this repository in your own local folder.

Use CCI_compute.R to compute the CCI.

This will require installation of the packages specified in that script.

In that script, Step 1 downloads the text data. In the master file, the text dataframe is "MPS_text_15Q3_23Q2.Rda", which is the text from the Bank of England Monetary Policy Summary from 2015 Q3 to 2023 Q2, as used in the Working Paper. The user will need to replace this text dataframe with their own, following the instructions in the script.

Then the file will run the source code from CCI_functions, and spit out a dataframe with the jargon, some other helpful information values, and, crucially, the CCI.
