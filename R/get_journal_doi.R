# get_journal_doi.R
# get the journal from the DOI; without PLOS start
# December 2026

get_journal_doi = function(doi) {
  journal = case_when(
    str_detect(doi, '\\.pone') ~ 'ONE',
    str_detect(doi, '\\.pmed') ~ 'Medicine',
    str_detect(doi, '\\.pntd') ~ 'Neglected Tropical Diseases',
    str_detect(doi, '\\.pgen') ~ 'Genetics',
    str_detect(doi, '\\.ppat') ~ 'Pathogens',
    str_detect(doi, '\\.pgph') ~ 'Global Public Health',
    str_detect(doi, '\\.pbio') ~ 'Biology',
    str_detect(doi, '\\.pclm') ~ 'Climate',
    str_detect(doi, '\\.pcbi') ~ 'Computational Biology',
    str_detect(doi, '\\.pdig') ~ 'Digital Health',
    str_detect(doi, '\\.pwat') ~ 'Water',
    str_detect(doi, '\\.pstr') ~ 'Sustainability and Transformation',
    str_detect(doi, '\\.pcsy') ~ 'Complex Systems'
  )
  return(journal)
}
