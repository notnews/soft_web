# soft_web

Run scripts 01 and 03 from the repository root with the original input
files. The archived tables and figures predate the source corrections.
Rebuilding them requires the underlying GTOWN summaries, predictions and
Top 10 aggregates, which are absent from this checkout.

* Coverage dates are the first and last observed month for each source
  or source and category. They can span gaps in collection.
* Both GTOWN prediction summaries keep Yahoo Asia separate from Yahoo.
  Tables use the most likely topic. Plots sum the probabilities of all
  soft topics for each record, so their averages can differ from the
  proportion of records whose most likely topic is soft.
* Script 04 constructs a separate historical desk indicator. For example,
  Health counts as soft in that indicator and hard in the prediction
  summaries. Unmatched desks fail the membership test. A desk-based trend
  can therefore reflect changes in naming or coverage.

Run `Rscript tests/summaries.R` with tidyverse installed to check the
transformations on small examples without the archives.
