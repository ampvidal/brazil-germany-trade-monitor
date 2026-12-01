# Text with accents, dashes and arrows needs a UTF-8 locale (Rscript can start in the C locale on Linux).
if (!isTRUE(l10n_info()[["UTF-8"]])) invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
suppressPackageStartupMessages(library(tidyverse))

# ---- Validation -------------------------------------------------------------

validate_panel <- function(d, years) {
  required <- c("year", "flow", "sh2", "fob")
  stopifnot(all(required %in% names(d)), nrow(d) > 0,
            !anyNA(d[required]), all(is.finite(d$fob)), all(d$fob >= 0),
            all(d$flow %in% c("Exports", "Imports")),
            all(str_detect(d$sh2, "^[0-9]{2}$")))
  if (anyDuplicated(d[c("year", "flow", "sh2")])) stop("Duplicate panel keys")
  if (nrow(anti_join(expand_grid(year=years, flow=c("Exports", "Imports")),
                     distinct(d, year, flow), by=c("year", "flow"))))
    stop("Missing year or flow: do not interpret missing files as zero trade")
  invisible(d)
}

# ---- Indicators -------------------------------------------------------------

# Contribution of each HS2 chapter to the change in the bilateral balance:
# (X[j,end] - X[j,base]) - (M[j,end] - M[j,base]). Chapters absent in one year are zero.
decompose <- function(d, base_year, end_year) {
  if (!all(c(base_year, end_year) %in% d$year) || base_year >= end_year)
    stop("Invalid comparison years")
  changes <- d |> filter(year %in% c(base_year, end_year)) |>
    select(year, flow, sh2, fob) |>
    complete(year=c(base_year, end_year), flow=c("Exports", "Imports"), sh2, fill=list(fob=0)) |>
    group_by(flow, sh2) |>
    summarise(delta=fob[year==end_year] - fob[year==base_year], .groups="drop") |>
    pivot_wider(names_from=flow, values_from=delta) |>
    mutate(contribution=Exports - Imports) |> arrange(desc(abs(contribution)))
  bal <- d |> group_by(year) |>
    summarise(b=sum(fob[flow=="Exports"]) - sum(fob[flow=="Imports"]))
  target <- bal$b[bal$year==end_year] - bal$b[bal$year==base_year]
  stopifnot(abs(sum(changes$contribution) - target) < max(1, abs(target)) * 1e-10)
  changes
}

indicators <- function(d, base_year, end_year, last_base=end_year - 1L) {
  validate_panel(d, sort(unique(d$year)))
  totals <- d |> group_by(year, flow) |> summarise(fob=sum(fob), .groups="drop")
  if (any(totals$fob <= 0)) stop("Undefined shares: zero flow total")
  shares <- d |> group_by(year, flow) |> mutate(share=fob / sum(fob)) |> ungroup()
  concentration <- shares |> group_by(year, flow) |>
    summarise(HHI=sum(share^2), CR5=sum(head(sort(share, decreasing=TRUE), 5)),
              chapters=n(), .groups="drop")
  balance <- totals |> pivot_wider(names_from=flow, values_from=fob) |>
    mutate(balance=Exports - Imports, coverage=Exports / Imports)
  out <- list(totals=totals, shares=shares, concentration=concentration, balance=balance,
              changes=decompose(d, base_year, end_year))
  if (last_base > base_year && last_base < end_year)
    out$changes_last <- decompose(d, last_base, end_year)
  out
}

# ---- Labels -----------------------------------------------------------------

# Short chapter names for charts and text. Official names (Comex Stat dictionary) stay in
# data/processed/chapters.csv; chapters not listed here fall back to a truncated official name.
SHORT_LABELS <- tribble(
  ~sh2, ~short_en, ~short_pt,
  "02", "Meat", "Carnes",
  "08", "Fruit and nuts", "Frutas",
  "09", "Coffee, tea and spices", "Caf\u00e9, ch\u00e1 e especiarias",
  "12", "Oil seeds", "Sementes oleaginosas",
  "17", "Sugars", "A\u00e7\u00facares",
  "20", "Fruit and vegetable preparations", "Prepara\u00e7\u00f5es de frutas e hortali\u00e7as",
  "23", "Food-industry residues (animal feed)", "Res\u00edduos alimentares (ra\u00e7\u00f5es)",
  "24", "Tobacco", "Tabaco",
  "26", "Ores, slag and ash", "Min\u00e9rios",
  "27", "Mineral fuels and oils", "Combust\u00edveis minerais",
  "28", "Inorganic chemicals", "Qu\u00edmicos inorg\u00e2nicos",
  "29", "Organic chemicals", "Qu\u00edmicos org\u00e2nicos",
  "30", "Pharmaceuticals", "Farmac\u00eauticos",
  "31", "Fertilisers", "Adubos e fertilizantes",
  "32", "Dyes, paints and varnishes", "Tintas e corantes",
  "33", "Essential oils and cosmetics", "\u00d3leos essenciais e cosm\u00e9ticos",
  "34", "Soaps and lubricants", "Sab\u00f5es e lubrificantes",
  "38", "Miscellaneous chemical products", "Produtos qu\u00edmicos diversos",
  "39", "Plastics", "Pl\u00e1sticos",
  "40", "Rubber", "Borracha",
  "41", "Hides and leather", "Peles e couros",
  "44", "Wood", "Madeira",
  "47", "Wood pulp", "Celulose",
  "48", "Paper and paperboard", "Papel e cart\u00e3o",
  "64", "Footwear", "Cal\u00e7ados",
  "68", "Stone and cement articles", "Obras de pedra e cimento",
  "71", "Precious stones and metals", "Pedras e metais preciosos",
  "72", "Iron and steel", "Ferro e a\u00e7o",
  "73", "Articles of iron or steel", "Obras de ferro ou a\u00e7o",
  "74", "Copper", "Cobre",
  "76", "Aluminium", "Alum\u00ednio",
  "82", "Tools and cutlery", "Ferramentas",
  "84", "Machinery and mechanical appliances", "M\u00e1quinas e equipamentos mec\u00e2nicos",
  "85", "Electrical machinery and equipment", "M\u00e1quinas e materiais el\u00e9tricos",
  "86", "Railway equipment", "Material ferrovi\u00e1rio",
  "87", "Motor vehicles and parts", "Ve\u00edculos e autope\u00e7as",
  "88", "Aircraft and parts", "Aeronaves e partes",
  "90", "Optical, medical and measuring instruments", "Instrumentos \u00f3pticos e m\u00e9dicos",
  "94", "Furniture", "M\u00f3veis",
  "99", "Special transactions", "Opera\u00e7\u00f5es especiais")

add_short_labels <- function(labels) {
  trunc <- function(x) str_trunc(str_remove(x, "[;,].*$"), 40)
  labels |> left_join(SHORT_LABELS, by="sh2") |>
    mutate(short_en=coalesce(short_en, trunc(label)),
           short_pt=coalesce(short_pt, trunc(label_pt)))
}

# ---- Charts -----------------------------------------------------------------

PALETTE <- c(Exports="#257de0", Imports="#f47230", Balance="#666666",
             positive="#257de0", negative="#ec4647", ink="#191919", muted="#666666", grid="#e6e6e6")

theme_trade <- function() {
  theme_minimal(base_size=13) +
    theme(panel.grid.minor=element_blank(), panel.grid.major.x=element_blank(),
          panel.grid.major.y=element_line(colour=PALETTE[["grid"]], linewidth=0.4),
          plot.title=element_text(face="bold", size=16, colour=PALETTE[["ink"]]),
          plot.title.position="plot", plot.caption.position="plot",
          plot.subtitle=element_text(colour=PALETTE[["muted"]], margin=margin(b=10)),
          plot.caption=element_text(colour=PALETTE[["muted"]], size=9, hjust=0),
          axis.text=element_text(colour=PALETTE[["muted"]]),
          strip.text=element_text(face="bold", size=12, hjust=0, colour=PALETTE[["ink"]]),
          legend.position="top", legend.justification="left",
          plot.background=element_rect(fill="white", colour=NA),
          plot.margin=margin(14, 18, 10, 14))
}

bn <- function(x) paste0("US$ ", formatC(x / 1e9, digits=1, format="f"), " bn")

DEFAULT_TITLES <- list(flows="Brazil\u2013Germany bilateral trade", composition="Trade composition",
                       concentration="Product concentration", contributions="Contributions to balance change")

make_plots <- function(a, labels, base_year, end_year, out, synthetic=FALSE, titles=DEFAULT_TITLES) {
  titles <- modifyList(DEFAULT_TITLES, titles)
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  if (!"short_en" %in% names(labels)) {
    if (!"label_pt" %in% names(labels)) labels$label_pt <- labels$label
    labels <- add_short_labels(labels)
  }
  name_of <- function(code) labels$short_en[match(code, labels$sh2)] |> coalesce(paste("HS", code))
  tag <- if (synthetic) "SYNTHETIC TEST DATA | NOT ECONOMIC FINDINGS" else
    "Source: MDIC / Comex Stat API. Goods, Brazilian reporting. Current US$, FOB for both flows."
  years <- sort(unique(a$totals$year))

  # 1. Flows and balance: one panel per series, each on its own zoomed scale ----
  flows <- bind_rows(a$totals, transmute(a$balance, year, flow="Balance", fob=balance)) |>
    mutate(v=fob / 1e9)
  growth <- flows |> group_by(flow) |> arrange(year) |>
    summarise(first=first(v), last=last(v), .groups="drop") |>
    mutate(head=case_when(
      flow=="Exports" ~ sprintf("Exports to Germany: %+.0f%% since %d", 100 * (last / first - 1), min(years)),
      flow=="Imports" ~ sprintf("Imports from Germany: %+.0f%% since %d", 100 * (last / first - 1), min(years)),
      TRUE ~ sprintf("Balance: deficit %s by US$ %.1f bn", if_else(last < first, "up", "down"), abs(last - first))))
  flows <- flows |> left_join(select(growth, flow, head), by="flow") |>
    mutate(head=factor(head, growth$head[match(c("Exports", "Imports", "Balance"), growth$flow)]))
  pad <- flows |> group_by(head) |> summarise(lo=min(v) - 0.18 * diff(range(v)) - 0.05,
                                              hi=max(v) + 0.22 * diff(range(v)) + 0.05, .groups="drop") |>
    pivot_longer(c(lo, hi), values_to="v") |> mutate(year=min(years))
  f1 <- ggplot(flows, aes(year, v, colour=flow)) +
    geom_blank(data=pad, aes(year, v), inherit.aes=FALSE) +
    geom_line(linewidth=1.3) +
    geom_point(size=3.4, shape=21, fill="white", stroke=1.6) +
    geom_label(aes(label=formatC(v, digits=1, format="f")), vjust=-0.75, size=4.2, fontface="bold",
               fill="white", label.size=0, label.padding=unit(0.12, "lines"), show.legend=FALSE) +
    facet_wrap(~ head, nrow=1, scales="free_y") +
    scale_colour_manual(values=c(Exports=PALETTE[["Exports"]], Imports=PALETTE[["Imports"]],
                                 Balance=PALETTE[["negative"]]), guide="none") +
    scale_x_continuous(breaks=years, expand=expansion(add=0.35)) +
    scale_y_continuous(labels=function(x) formatC(x, digits=1, format="f"), n.breaks=5) +
    labs(title=titles$flows,
         subtitle=paste0("Annual values, US$ billion. Each panel has its own scale to show the change; ",
                         "the balance is exports minus imports."),
         x=NULL, y=NULL, caption=tag) +
    theme_trade() + theme(panel.spacing.x=unit(1.6, "lines"), axis.text.x=element_text(size=10))

  # 2. Composition: 2025 shares, with the 2021 share of the same chapters for comparison
  ref <- a$shares |> filter(year==base_year) |> select(flow, sh2, share0=share)
  comp <- a$shares |> filter(year==end_year) |> group_by(flow) |>
    mutate(rank=min_rank(desc(fob)), group=if_else(rank <= 6, sh2, "Other")) |> ungroup() |>
    left_join(ref, by=c("flow", "sh2")) |>
    group_by(flow, group) |> summarise(share=sum(share), fob=sum(fob), share0=sum(share0, na.rm=TRUE),
                                       .groups="drop") |>
    group_by(flow) |> mutate(share0=if_else(group=="Other", 1 - sum(share0[group!="Other"]), share0)) |>
    ungroup() |>
    mutate(name=if_else(group=="Other", "All other chapters", name_of(group)),
           pp=100 * (share - share0),
           txt=paste0(scales::percent(share, accuracy=1), "   ",
                      if_else(abs(pp) < 0.5, "= ", sprintf("%+.0f pp", pp))),
           order=if_else(group=="Other", -1, share),
           name=fct_reorder(paste0(name, "___", flow), order),
           head=if_else(flow=="Exports", paste0("Exports to Germany: ", bn(ave(fob, flow, FUN=sum))),
                        paste0("Imports from Germany: ", bn(ave(fob, flow, FUN=sum)))))
  comp$head <- factor(comp$head, unique(comp$head[order(comp$flow)]))
  f2 <- ggplot(comp, aes(y=name)) +
    geom_col(aes(share, fill=flow), width=0.72) +
    geom_errorbar(aes(xmin=share0, xmax=share0), width=0.84, orientation="y",
                  colour=PALETTE[["ink"]], linewidth=1.1) +
    geom_text(aes(x=pmax(share, share0), label=txt), hjust=-0.12, size=4, colour=PALETTE[["ink"]]) +
    facet_wrap(~ head, scales="free_y") +
    scale_y_discrete(labels=function(x) str_wrap(sub("___.*$", "", x), width=18)) +
    scale_fill_manual(values=PALETTE, guide="none") +
    scale_x_continuous(labels=scales::percent, breaks=seq(0, 1, 0.1), expand=expansion(mult=c(0, 0.36))) +
    coord_cartesian(clip="off") +
    labs(title=paste0(titles$composition, " (", end_year, ")"),
         subtitle=paste0("Share of each flow by HS2 chapter. Bars = ", end_year, "; black tick = ", base_year,
                         "; pp = change in percentage points since ", base_year),
         x=NULL, y=NULL, caption=tag) +
    theme_trade() + theme(panel.grid.major.y=element_blank(), strip.clip="off",
                          panel.grid.major.x=element_line(colour=PALETTE[["grid"]], linewidth=0.4),
                          axis.text.y=element_text(size=11.5, colour=PALETTE[["ink"]], lineheight=0.9),
                          panel.spacing.x=unit(2.5, "lines"))

  # 3. Concentration: zoomed scales and every value labelled ----------------------
  conc <- a$concentration |> pivot_longer(c(CR5, HHI), names_to="metric", values_to="value") |>
    mutate(metric=factor(metric, c("CR5", "HHI"),
                         c("CR5: share of the five largest chapters", "HHI: sum of squared chapter shares")),
           txt=if_else(str_starts(metric, "CR5"), scales::percent(value, accuracy=1), sprintf("%.3f", value)))
  top_flow <- conc |> group_by(metric, flow) |> summarise(m=mean(value), .groups="drop") |>
    group_by(metric) |> mutate(upper=m==max(m)) |> ungroup() |> select(metric, flow, upper)
  conc <- left_join(conc, top_flow, by=c("metric", "flow"))
  conc_end <- conc |> filter(year==max(year))
  f3 <- ggplot(conc, aes(year, value, colour=flow)) +
    geom_line(linewidth=1.3) +
    geom_point(size=3.2, shape=21, fill="white", stroke=1.5) +
    geom_label(aes(label=txt, vjust=if_else(upper, -0.6, 1.6)), size=3.8, fill="white", label.size=0,
               label.padding=unit(0.1, "lines"), show.legend=FALSE) +
    geom_text(data=conc_end, aes(label=flow), hjust=-0.35, size=4.2, fontface="bold", show.legend=FALSE) +
    facet_wrap(~ metric, scales="free_y") +
    scale_colour_manual(values=PALETTE, guide="none") +
    scale_x_continuous(breaks=years, expand=expansion(add=c(0.3, 1.1))) +
    scale_y_continuous(expand=expansion(mult=0.2),
                       labels=function(x) if (all(x[!is.na(x)] > 0.3)) scales::percent(x, accuracy=1) else
                         sprintf("%.2f", x)) +
    labs(title=titles$concentration,
         subtitle="Product concentration across all HS2 chapters, by year and flow; higher = more concentrated. Scales do not start at zero.",
         x=NULL, y=NULL, caption=tag) +
    theme_trade() + theme(panel.spacing.x=unit(2, "lines"))

  # 4. Contributions: diverging bars sorted by contribution, coloured by the side that drove them
  top <- head(a$changes$sh2, 10)
  total <- sum(a$changes$contribution) / 1e9
  contrib <- a$changes |> mutate(group=if_else(sh2 %in% top, sh2, "Other")) |>
    group_by(group) |> summarise(v=sum(contribution) / 1e9, dX=sum(Exports), dM=sum(Imports), .groups="drop") |>
    mutate(source=case_when(group=="Other" ~ "Other chapters (net)",
                            abs(dX) >= abs(dM) ~ "Exports", TRUE ~ "Imports"),
           how=case_when(group=="Other" ~ "",
                         source=="Exports" ~ if_else(dX > 0, "exports up", "exports down"),
                         TRUE ~ if_else(dM > 0, "imports up", "imports down")),
           name=if_else(group=="Other", "All other chapters",
                        paste0(str_wrap(name_of(group), width=30), " (", how, ")")),
           order=if_else(group=="Other", -Inf, v))
  contrib <- bind_rows(contrib, tibble(name=paste0("Change in the balance, ", base_year, "–", end_year),
                                       v=total, source="Total", order=Inf)) |>
    mutate(name=fct_reorder(name, order))
  lim <- max(abs(contrib$v)) * 1.3
  src_cols <- c(Exports=PALETTE[["Exports"]], Imports=PALETTE[["Imports"]], Total="#4d4d4d",
                `Other chapters (net)`="#b3b3b3")
  f4 <- ggplot(contrib, aes(v, name, fill=source)) +
    geom_col(width=0.68) +
    geom_hline(yintercept=nrow(contrib) - 0.5, colour="#bdbdbd", linewidth=0.5) +
    geom_vline(xintercept=0, colour="#7a7a7a", linewidth=0.5) +
    geom_text(aes(label=sprintf("%+.2f", v), hjust=if_else(v >= 0, -0.15, 1.15),
                  fontface=if_else(source=="Total", "bold", "plain")), size=4, colour=PALETTE[["ink"]]) +
    scale_fill_manual(values=src_cols, breaks=c("Exports", "Imports"),
                      labels=c("Change driven by Brazil's exports", "Change driven by imports from Germany"),
                      name=NULL) +
    scale_x_continuous(limits=c(-lim, lim), breaks=seq(-2, 2, 0.5),
                       labels=function(x) sprintf("%+.1f", x)) +
    labs(title=titles$contributions,
         subtitle=paste0("Contribution of each HS2 chapter to the change in Brazil's balance with Germany, ",
                         base_year, " to ", end_year, " (US$ billion)\nContributions add up to the total change. Colour shows whether exports or imports drove each change."),
         x="← worsens Brazil's balance          improves Brazil's balance →", y=NULL, caption=tag) +
    theme_trade() + theme(panel.grid.major.y=element_blank(),
                          panel.grid.major.x=element_line(colour=PALETTE[["grid"]], linewidth=0.4),
                          axis.text.y=element_text(size=11.5, colour=PALETTE[["ink"]], lineheight=0.9),
                          axis.title.x=element_text(colour=PALETTE[["muted"]], size=11, margin=margin(t=8)),
                          legend.text=element_text(size=11), legend.key.size=unit(0.9, "lines"))

  plots <- list(flows=f1, composition=f2, concentration=f3, contributions=f4)
  sizes <- list(flows=c(13, 5.6), composition=c(13, 6), concentration=c(12, 5.8), contributions=c(12, 7.4))
  iwalk(plots, ~ggsave(file.path(out, paste0(.y, ".png")), .x, width=sizes[[.y]][1], height=sizes[[.y]][2],
                       dpi=200, bg="white"))
  invisible(plots)
}
