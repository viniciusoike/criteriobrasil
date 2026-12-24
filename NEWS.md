# criteriobrasil (development version)

- Added `cceb_edition_for()` to find the CCEB edition in force on a given date.
- Added `cceb_classify()` to score and classify the households of a survey.
- Added `cceb_score_table()` to show the points, cutoffs, and class distribution of an edition as `gt` tables.
- Added `deflate_brl()` to deflate amounts in reais with an embedded monthly IPCA series.
- Added the vignette "Which edition should I use?".
- Fixed `cceb_get()` with `edition = "all"`, where editing the result in place with `data.table` also changed later results.

# criteriobrasil 0.1.0

- Added `cceb_get()` to download clean CCEB tables from GitHub release assets.
- Added `cceb_list_tables()` to inspect available tables and editions without a network request.
- Corrected geographic assignments in the 2011, 2012, and 2014 metropolitan distributions.
- Added the 2007 distribution published in the 2009 edition.
- Added the 2013 income and distribution tables transcribed from images in the source PDF.
