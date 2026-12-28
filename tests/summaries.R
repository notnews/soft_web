# Exercise the actual transformations without reading the original archives.
suppressPackageStartupMessages(library(tidyverse))
run_assignments <- function(path, targets) {
  for (expr in parse(path)) {
    if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
        deparse1(expr[[2]]) %in% targets && !grepl("read_csv", deparse1(expr))) {
      eval(expr, envir = parent.frame())
    }
  }
}

top10_12 <- tibble(src = c("fox", "fox_politics", "nyt"),
                   date = c("01Jul2012", "02Aug2012", "01Oct2012"),
                   data_cat = c("homepage", "politics", "homepage"))
top10_16 <- tibble(src = c("fox", "nyt"), date = c("01Sep2016", "02Nov2016"),
                   data_cat = c("homepage", "homepage"))
run_assignments("scripts/03_summary_stats_top10.R",
                c("top10_12", "top10_16", "top10", "top10_1", "top10_2"))
fox <- filter(top10_2, Source == "Fox News")
politics <- filter(top10_1, Category == "Politics")
print(top10_1)
stopifnot(nrow(fox) == 1, fox$Total == 3, fox$`End Date` == "2016-09",
          nrow(politics) == 1, politics$`Start Date` == "2012-08",
          politics$`End Date` == "2012-08", sum(top10_1$Total) == 5)

gtown_pred <- tibble(news_source = c("Yahoo Asia News", "Yahoo news",
                                    " radio liberty ", "Unknown"),
                     date = 1, url = "", articleId = 1:4, label_name = "Sports")
for (expr in parse("scripts/01_summary_stats_gtown.R")) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      deparse1(expr[[2]]) %in% c("normalize_sources", "keeps", "gtown_pred", "gtown_pred1", "gtown_pred2") &&
      !grepl("read_csv", deparse1(expr))) eval(expr)
  if (exists("gtown_pred2")) break
}
stopifnot(identical(gtown_pred1$news_source, gtown_pred2$news_source),
          identical(gtown_pred1$news_source, c("Yahoo Asia", "Yahoo", "Radio Liberty")))

nyt10 <- data.frame(News.Desk = c("Business Financial Desk", "Weekend Desk"))
for (expr in parse("scripts/04_nyt_recode.R")) {
  if (grepl("read.csv", deparse1(expr))) next
  eval(expr)
  if (identical(deparse1(expr[[2]]), "nyt10$categories[nyt10$News.Desk %in% leisure]")) break
}
stopifnot(identical(nyt10$categories, c("Business Finance", "Leisure")))
