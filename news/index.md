# Changelog

## criteriobrasil (development version)

- Added
  [`cceb_edition_for()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_edition_for.md)
  to find the CCEB edition in force on a given date.
- Added
  [`cceb_classify()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_classify.md)
  to score and classify the households of a survey.
- Added
  [`cceb_score_table()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_score_table.md)
  to show the points, cutoffs, and class distribution of an edition as
  `gt` tables.
- Added
  [`deflate_brl()`](https://viniciusoike.github.io/criteriobrasil/reference/deflate_brl.md)
  to deflate amounts in reais with an embedded monthly IPCA series.
- Added the vignette “Which edition should I use?”.

## criteriobrasil 0.1.0

- Added
  [`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md)
  to download clean CCEB tables from GitHub release assets.
- Added
  [`cceb_list_tables()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_list_tables.md)
  to inspect available tables and editions without a network request.
- Corrected geographic assignments in the 2011, 2012, and 2014
  metropolitan distributions.
- Added the 2007 distribution published in the 2009 edition.
- Added the 2013 income and distribution tables transcribed from images
  in the source PDF.
