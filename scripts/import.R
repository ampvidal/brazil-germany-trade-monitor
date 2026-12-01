# Import Brazil-Germany trade by HS2 chapter from the official Comex Stat API (MDIC).
# Run from the repository root:
#   Rscript scripts/import.R            # uses the saved raw snapshot in data/raw/ if present
#   Rscript scripts/import.R --refresh  # downloads a new snapshot (values may be revised)
source("config.R")
source("R/functions.R")
suppressPackageStartupMessages({library(httr2); library(jsonlite)})

refresh <- "--refresh" %in% commandArgs(trailingOnly=TRUE)
api <- "https://api-comexstat.mdic.gov.br"
raw_dir <- "data/raw"
dir.create(raw_dir, recursive=TRUE, showWarnings=FALSE)
period <- list(from=paste0(min(YEARS), "-01"), to=paste0(max(YEARS), "-12"))
country <- sprintf("%03d", COUNTRY_CODE)

# POST a query to /general and cache the raw JSON response.
query <- function(name, body, language="en") {
  path <- file.path(raw_dir, paste0(name, ".json"))
  if (refresh || !file.exists(path)) {
    message("Downloading ", name)
    resp <- request(paste0(api, "/general")) |> req_url_query(language=language) |>
      req_body_json(body, auto_unbox=TRUE) |> req_retry(max_tries=4) |>
      req_timeout(300) |> req_perform()
    txt <- resp_body_string(resp)
    parsed <- fromJSON(txt)
    if (!isTRUE(parsed$success)) stop("API error for ", name, ": ", parsed$message)
    writeLines(txt, path, useBytes=TRUE)
  }
  as_tibble(fromJSON(path)$data$list)
}

body <- function(flow, details, monthly=TRUE, metrics="metricFOB") list(
  flow=flow, monthDetail=monthly, period=period,
  filters=list(list(filter="country", values=list(country))),
  details=as.list(details), metrics=as.list(metrics))

# Country name check: code 023 must be Germany.
countries <- request(paste0(api, "/tables/countries")) |> req_url_query(language="pt") |>
  req_retry(max_tries=4) |> req_perform() |> resp_body_json(simplifyVector=TRUE)
name <- countries$data$list$text[countries$data$list$id==country]
if (length(name)!=1 || name!="Alemanha") stop("Country code ", country, " is not Germany")

flows <- c(export="Exports", import="Imports")
parts <- list(); labels_en <- list(); labels_pt <- list(); checks <- list()
for (fl in names(flows)) {
  metrics <- if (fl=="import") c("metricFOB","metricCIF") else "metricFOB"
  x <- query(paste0(fl, "_chapter_monthly_en"), body(fl, "chapter", metrics=c(metrics, "metricKG")), "en")
  pt <- query(paste0(fl, "_chapter_annual_pt"), body(fl, "chapter", monthly=FALSE), "pt")
  tot <- query(paste0(fl, "_country_annual"), body(fl, "country", monthly=FALSE, metrics=metrics))
  x <- x |> mutate(year=as.integer(year), month=as.integer(monthNumber),
                   fob=as.numeric(metricFOB), kg=as.numeric(metricKG), cif=if ("metricCIF" %in% names(x)) as.numeric(metricCIF) else NA_real_,
                   sh2=chapterCode)
  if (anyNA(x$fob) || any(x$fob<0) || any(!str_detect(x$sh2,"^[0-9]{2}$"))) stop("Invalid rows in ", fl)
  coverage <- distinct(x, year, month) |> count(year)
  if (!setequal(coverage$year, YEARS) || any(coverage$n!=12)) stop("Incomplete monthly coverage in ", fl)
  annual <- x |> group_by(year, sh2) |> summarise(fob=sum(fob), kg=sum(kg), cif=sum(cif), .groups="drop")
  # Reconcile: chapter sums must match the country total reported by Comex Stat.
  rec <- annual |> group_by(year) |> summarise(chapter_sum=sum(fob), cif=sum(cif)) |>
    left_join(transmute(tot, year=as.integer(year), comexstat_total=as.numeric(metricFOB)), by="year") |>
    mutate(flow=flows[[fl]], difference=chapter_sum-comexstat_total)
  if (any(abs(rec$difference) > 1)) stop("Chapter sums do not reconcile with country totals: ", fl)
  checks[[fl]] <- rec
  parts[[fl]] <- annual |> transmute(year, flow=flows[[fl]], sh2, fob, kg)
  labels_en[[fl]] <- distinct(x, sh2, label=chapter)
  labels_pt[[fl]] <- distinct(pt, sh2=chapterCode, label_pt=chapter)
}

d <- bind_rows(parts) |> filter(fob>0) |> arrange(year, flow, sh2)
validate_panel(d, YEARS)
labels <- bind_rows(labels_en) |> distinct() |>
  left_join(distinct(bind_rows(labels_pt)), by="sh2") |> arrange(sh2)
if (anyDuplicated(labels$sh2) || anyNA(labels$label_pt)) stop("Ambiguous or missing chapter labels")

dir.create("data/processed", recursive=TRUE, showWarnings=FALSE)
write_csv(d, "data/processed/trade.csv")
write_csv(labels, "data/processed/chapters.csv")
write_csv(bind_rows(checks) |> select(flow, year, comexstat_total, chapter_sum, difference, cif),
          "data/processed/reconciliation.csv")
raw <- list.files(raw_dir, pattern="json$", full.names=TRUE)
write_csv(tibble(file=basename(raw), bytes=file.info(raw)$size, md5=unname(tools::md5sum(raw)),
                 modified=format(file.info(raw)$mtime, "%Y-%m-%d %H:%M:%S %Z")),
          "data/processed/manifest.csv")
message("Import complete: ", nrow(d), " year-flow-chapter rows; totals reconciled with Comex Stat.")
