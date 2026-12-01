# Offline tests with deliberately synthetic values. Writes only to temporary directories.
source("R/functions.R")
d <- tribble(~year,~flow,~sh2,~fob,
 2024,"Exports","09",60, 2024,"Exports","26",40,
 2024,"Imports","84",100,
 2025,"Exports","09",90, 2025,"Exports","84",10,
 2025,"Imports","84",120, 2025,"Imports","30",30)
a <- indicators(d,2024,2025)
stopifnot(a$concentration$HHI[a$concentration$year==2024 & a$concentration$flow=="Exports"]==0.52,
 all(a$concentration$CR5==1), sum(a$changes$contribution)== -50,
 a$changes$contribution[a$changes$sh2=="26"]== -40,
 a$changes$contribution[a$changes$sh2=="30"]== -30,
 is.null(a$changes_last))
# Multi-year comparison also yields the latest one-year decomposition.
d3 <- bind_rows(d, mutate(filter(d, year==2025), year=2023))
a3 <- indicators(d3,2023,2025)
stopifnot(!is.null(a3$changes_last), sum(a3$changes_last$contribution)== -50,
          abs(sum(a3$changes$contribution)) < 1e-9)
reject <- function(expr) stopifnot(inherits(tryCatch({force(expr);NULL},error=identity),"error"))
reject(validate_panel(filter(d,!(year==2024 & flow=="Imports")),2024:2025))
reject(validate_panel(bind_rows(d,d[1,]),2024:2025))
bad <- d; bad$fob[1] <- NA_real_; reject(validate_panel(bad,2024:2025))
reject(indicators(d,2025,2024))
# Short labels fall back to the official name when no curated label exists.
lab <- add_short_labels(tibble(sh2=c("09","97"), label=c("Coffee, tea", "Works of art; antiques"),
                               label_pt=c("Cafe", "Objetos de arte; antiguidades")))
stopifnot(lab$short_en[2]=="Works of art", lab$short_en[1]=="Coffee, tea and spices")
labels <- tibble(sh2=c("09","26","84","30"),label=c("Coffee test","Ore test","Machinery test","Pharma test"))
out <- tempfile(); make_plots(a,labels,2024,2025,out,synthetic=TRUE)
stopifnot(length(list.files(out,pattern="png$"))==4)
unlink(out,recursive=TRUE)
cat("PASS: accounting identity, concentration, entry/exit, validation, labels and four charts.\n")
