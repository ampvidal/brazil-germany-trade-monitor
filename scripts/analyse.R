# Indicators, tables, charts and the README results block. Run after scripts/import.R.
source("config.R")
source("R/functions.R")
if (!file.exists("data/processed/trade.csv")) stop("Run Rscript scripts/import.R first")
d <- read_csv("data/processed/trade.csv",
              col_types=cols(year=col_integer(), flow=col_character(), sh2=col_character(), fob=col_double()))
labels <- read_csv("data/processed/chapters.csv", col_types=cols(.default=col_character())) |> add_short_labels()
validate_panel(d, YEARS)
a <- indicators(d, BASE_YEAR, END_YEAR)
iwalk(a, ~write_csv(.x, file.path("data/processed", paste0(.y, ".csv"))))

# Chart titles state the finding. Revisit them whenever the data or period changes.
titles <- list(
  flows="Brazil buys more than twice as much from Germany as it sells",
  composition="Commodities go to Germany; manufactures and chemicals come back",
  concentration="Brazil's export basket to Germany is narrowing",
  contributions="Coffee offset most of the rise in German pharmaceuticals and machinery")
make_plots(a, labels, BASE_YEAR, END_YEAR, "figures", titles=titles)
saveRDS(list(a=a, labels=labels), "data/processed/analysis.rds")
writeLines(capture.output(sessionInfo()), "data/processed/session-info.txt")

# ---- README results block (English, generated) ------------------------------
f <- function(x) sprintf("US$ %.2f billion", x / 1e9)
pct <- function(x) scales::percent(x, accuracy=0.1)
nm <- function(code) labels$short_en[match(code, labels$sh2)]
b0 <- filter(a$balance, year==BASE_YEAR); b1 <- filter(a$balance, year==END_YEAR)
top <- a$shares |> filter(year==END_YEAR) |> group_by(flow) |> slice_max(fob, n=3, with_ties=FALSE) |>
  summarise(txt=paste0(nm(sh2), " (", pct(share), ")", collapse=", "))
conc <- a$concentration |> filter(year %in% c(BASE_YEAR, END_YEAR))
cv <- function(fl, m, y) conc[[m]][conc$flow==fl & conc$year==y]
ch <- a$changes |> head(4)
results <- c(
  paste0("- **Size and balance.** In ", END_YEAR, " Brazil exported ", f(b1$Exports), " to Germany and imported ",
         f(b1$Imports), ": a deficit of ", f(-b1$balance), ". Exports covered ", pct(b1$coverage),
         " of imports. The deficit widened from ", f(-b0$balance), " in ", BASE_YEAR, "."),
  paste0("- **What Brazil sells** (largest chapters, share of ", END_YEAR, " exports): ", top$txt[top$flow=="Exports"], "."),
  paste0("- **What Brazil buys** (largest chapters, share of ", END_YEAR, " imports): ", top$txt[top$flow=="Imports"], "."),
  paste0("- **Concentration.** The five largest chapters made up ", pct(cv("Exports","CR5",END_YEAR)),
         " of exports and ", pct(cv("Imports","CR5",END_YEAR)), " of imports. Export HHI rose from ",
         sprintf("%.3f", cv("Exports","HHI",BASE_YEAR)), " to ", sprintf("%.3f", cv("Exports","HHI",END_YEAR)),
         "; import HHI stayed near ", sprintf("%.2f", cv("Imports","HHI",END_YEAR)), "."),
  paste0("- **Balance change, ", BASE_YEAR, "\u2013", END_YEAR, ": ", f(sum(a$changes$contribution)), ".** Largest contributions: ",
         paste0(nm(ch$sh2), " ", sprintf("%+.2f", ch$contribution / 1e9), collapse=", "),
         " (US$ billion). The ", END_YEAR - 1, "\u2013", END_YEAR, " change was only ",
         f(sum(a$changes_last$contribution)), ", as large chapter movements offset each other."))
readme <- readLines("README.md", encoding="UTF-8")
start <- match("<!-- RESULTS_START -->", readme); end <- match("<!-- RESULTS_END -->", readme)
writeLines(enc2utf8(c(readme[seq_len(start)], results, readme[end:length(readme)])), "README.md", useBytes=TRUE)
message("Analysis complete: figures/, data/processed/ and README results updated.")
