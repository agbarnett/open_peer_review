# Who chooses open peer review?

Research Questions: 

1. What are the characteristics of articles at _PLOS ONE_ where the authors chose open peer review?

2. Does choosing open peer review predict research quality via citations and retractions?

Before publication, authors can choose to have the peer review published alongside their paper, providing the binary outcome of opting in to open peer review (yes/no).

The _R_ files are in order of execution with a prefix of:

* 0_ read in the XML files and exclude papers that were not peer reviewed. XML data downloaded from [PLOS](https://plos.org/resource/open-peer-review/). 
* 1_ validate the data
* 2_ process the authors' countries and papers' topics
* 3_ add the authors number of papers
* 4_ run the statistical models for the quality outcomes (citations and retractions); random sample of reviews for checking; run the stability selection
* 5_ report main model and run model checks
* 6_ stability selection for the model of retractions dependent on open peer review
* 99_ other files, including some functions

The `run_all.R` file gives the run order of files. The difficult stages in re-running the entire pipeline are: a) requesting data from the _OpenAlex_ API takes time and may result in "too many request" errors (`2_process.R` and `3_add_author_experience.R`), b) the bootstrap samples for the stability selection take some time; I ran them in batches on a high-performance computer (`4_stability_selection.R` and `6_stability_selection_retraction.R`). The file `run_from_stage_4.R` runs the results from stage&nbsp;4 only which does not require interaction with an API and creates the tables and figures. However, the stability selection with 500&nbsp;bootstrap does take some time. A run by the _Journal of Reproducible Statistics_ team took five hours with six parallel workers and used about 47&nbsp;GB.

There is one _Python_ file called `python_sentiment.txt` which runs the sentiment analysis using the data `Sentiment_Analysis_nov23.xlsx'.

## How the key files and data are inter-linked

![Network diagram](figures/99_program_network.jpg)

The boxes are programs and the lines between boxes are data sets.

The subfolders are:

* `R` for R functions.
* `checks` for random checks of the data.
* `data` data in _R_ format.
* `figures` for figures.
* `results` for results in RData format, latex-ready tables, rmarkdown reports. (The file 4_retractions_models.RData was too large to share.)
* `reviews` a random selection of the open peer reviews

## Access dates

| Database | Date downloaded or accessed | 
| -------- | -------- | 
| [PLOS XML](https://plos.org/text-and-data-mining/) for papers  | 1 March 2026  | 
| [OpenAlex](http://openalex.org/) for authors' paper counts  | 17 November 2026  | 
| [Annulled](https://dbrech.irit.fr/pls/apex/f?p=9999:33) and [Problematic Paper Screener](https://www.irit.fr/~Guillaume.Cabanac/problematic-paper-screener/) for retractions and expressions of concern | 8 August 2026 | 
| [DORA](https://sfdora.org/signers/) signatory counts | 6 April 2026 | 
| [PubMed](https://sfdora.org/signers/) for preprint numbers | 6 April 2026 | 

## Missing files

Two results files were too large to share on _GitHub_:

* `results/4_retraction_models.RData`
* `results/4_citation_models.RData`

## Publication

The related paper was published in the _Journal of Reproducible Statistics_, DOI: [10.68365/jrepstat.2026.21](https://doi.org/10.68365/jrepstat.2026.21).

<details><summary>R version and packages</summary>
<p>

```
R version 4.5.2 (2025-10-31 ucrt)
Platform: x86_64-w64-mingw32/x64
Running under: Windows 11 x64 (build 26100)

Matrix products: default
  LAPACK version 3.12.1

locale:
[1] LC_COLLATE=English_Australia.utf8  LC_CTYPE=English_Australia.utf8   
[3] LC_MONETARY=English_Australia.utf8 LC_NUMERIC=C                      
[5] LC_TIME=English_Australia.utf8    

time zone: Australia/Brisbane
tzcode source: internal

attached base packages:
[1] stats     graphics  grDevices utils     datasets  methods   base     

other attached packages:
[1] broom_1.0.11    survminer_0.5.1 ggpubr_0.6.2    survival_3.8-6 
[5] gridExtra_2.3   ggplot2_4.0.2   stringr_1.6.0   dplyr_1.1.4    

loaded via a namespace (and not attached):
 [1] utf8_1.2.6         generics_0.1.4     tidyr_1.3.1       
 [4] rstatix_0.7.3      stringi_1.8.7      lattice_0.22-7    
 [7] digest_0.6.39      magrittr_2.0.4     evaluate_1.0.5    
[10] grid_4.5.2         RColorBrewer_1.1-3 fastmap_1.2.0     
[13] Matrix_1.7-4       backports_1.5.0    Formula_1.2-5     
[16] purrr_1.2.0        scales_1.4.0       textshaping_1.0.4 
[19] abind_1.4-8        cli_3.6.5          KMsurv_0.1-6      
[22] rlang_1.1.6        splines_4.5.2      withr_3.0.2       
[25] yaml_2.3.11        tools_4.5.2        ggsignif_0.6.4    
[28] km.ci_0.5-6        vctrs_0.6.5        R6_2.6.1          
[31] zoo_1.8-14         lifecycle_1.0.5    car_3.1-3         
[34] ragg_1.5.0         pkgconfig_2.0.3    pillar_1.11.1     
[37] gtable_0.3.6       data.table_1.17.8  glue_1.8.0        
[40] systemfonts_1.3.1  xfun_0.54          tibble_3.3.0      
[43] tidyselect_1.2.1   rstudioapi_0.17.1  knitr_1.50        
[46] xtable_1.8-4       survMisc_0.5.6     farver_2.1.2      
[49] htmltools_0.5.9    rmarkdown_2.30     carData_3.0-5     
[52] labeling_0.4.3     compiler_4.5.2     S7_0.2.1     
```

</p>
</details>