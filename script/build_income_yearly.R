# Builds data/IncomeGroupYearly.rds: World Bank income group per country (ISO3)
# and calendar year 1971-2025. Year t gets the group based on GNI of year t
# (data_year = t, i.e. World Bank fiscal year t+2). Before a country's first
# classification (1987 for most) its first group is carried back; years in
# which it was not classified keep its last group. Run from the app folder.
repo <- "."
# Tidy copy of the World Bank OGHIST workbook (OGHIST_2026_10_08.xlsx), one row
# per economy and fiscal year; data_year = fiscal_year - 2.
src <- "https://raw.githubusercontent.com/datasets/world-bank-income-groups/main/data/income-groups.csv"
g <- read.csv(src, stringsAsFactors = FALSE)
lab <- c(low="Low income","lower-middle"="Lower middle income","upper-middle"="Upper middle income",high="High income")
codes <- unique(na.omit(c(readRDS(file.path(repo,"data/VDemCmap.rds"))$Code,
                         readRDS(file.path(repo,"data/WGImap.rds"))$Code,
                         readRDS(file.path(repo,"data/FSImap.rds"))$Code)))
years <- 1971:2025
out <- do.call(rbind, lapply(codes, function(cc) {
  x <- g[g$iso3 == cc, ]
  if (nrow(x) == 0) return(data.frame(Code=cc, Year=years, Income.group="Not classified", Income.note="never classified by the World Bank"))
  x <- x[order(x$data_year), ]
  first <- min(x$data_year)
  grp <- character(length(years)); note <- character(length(years)); last <- NA
  for (i in seq_along(years)) {
    y <- years[i]
    if (y %in% x$data_year) { last <- lab[x$income_group[x$data_year == y]]; grp[i] <- last; note[i] <- "World Bank" }
    else if (y < first) { grp[i] <- lab[x$income_group[x$data_year == first]]; note[i] <- paste0("carried back from ", first) }
    else { grp[i] <- last; note[i] <- "carried forward (not classified this year)" }
  }
  data.frame(Code=cc, Year=years, Income.group=unname(grp), Income.note=note)
}))
saveRDS(out, file.path(repo, "data/IncomeGroupYearly.rds"))
print(table(out$Income.note)); print(subset(out, Code=="VEN" & Year>=2017))
