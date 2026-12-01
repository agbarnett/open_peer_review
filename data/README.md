# PLOS open review data

The data are based on the full corpus of PLOS papers available [here](https://plos.org/text-and-data-mining/).

## Files

* `0_funder_info.RData`, meta-data on funders
* `0_unprocessed.RData`, after reading in the XML data for the full PLOS corpus
* `2_reviews.RData`, randomly selected reviews
* `2_processed.RData`, processed data that includes citations and retractions, and authors' countries
* `3_plus_experience.RData`, further processed by adding author's experience from _OpenAlex_
* `all_countries.csv`, data on all countries used to help with assigning authors' countries
* `pone.0281659.s001.xlsx`, is Excel data from DOI: [10.1371/journal.pone.0281659](https://journals.plos.org/plosone/article?id=10.1371/journal.pone.0281659) and is used to verify our estimates of the country-level rate of preprints
* `funderNames.csv`, funder ID numbers and names
* `Sentiment_Analysis_may5.xlsx` & `Sentiment_Analysis_nov23.xlsx`, Sentiment analyses comparing reviews from _PLOS Medicine_ and _BMC Medicine_. Worksheet also includes python code. 
* `annulled_2026_08_08.csv`, retractions from the _Problematic Paper Screener_
* `concerning_2026_08_08.csv`, expressions of concern from the _Problematic Paper Screener_

Deleted `v2.10-2026-07-20-ror-data.csv` as it is large and the data could not be used (see `99_open_science_by_country.R`). 

## Data dictionary for analysis data

* doi = digital object identifier (character)
* journal = PLOS journal, e.g., PLOS ONE (character)
* type = article type, e.g., research article (character)
* n_authors = number of authors (integer)
* n_orcids = number of authors with an ORCID (integer)
* subject = articles subjects (list format) 
* n_emails = number of author emails given (integer) 
* no_conflict = no conflicts of interest (TRUE/FALSE) 
* received = date paper was received at journal (date)
* published = date paper was published (date)
* review_available = open peer review report available (dependent variable, TRUE/FALSE)
* edomain = email domain (list format)
* country = authors' countries (list format)
* citations = citation counts from _OpenAlex_ (integer)
* oa_retracted = retracted according to _OpenAlex_ (TRUE/FALSE)
* retracted = retracted according to _RetractionWatch_ database on _CrossRef_  (TRUE/FALSE)
* time_to_retraction = time from publication to retraction or right-censoring (days)
* time_between = peer review time, the time between submission and acceptance (days)
* funder_number_consolidated = funder number (list)
* author_papers = author's paper numbers at submission (integer)
* atype = which author was used for author_papers (character)
