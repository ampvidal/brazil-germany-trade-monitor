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

  # 1. Flows and balance -----------------------------------------------------
  lines <- a$totals
  ends <- lines |> filter(year==max(year)) |> mutate(txt=paste0(flow, "\n", bn(fob)))
  f1 <- ggplot() +
    geom_col(data=a$balance, aes(year, balance / 1e9), fill="#d9d9d9", width=0.55) +
    geom_text(data=a$balance, aes(year, balance / 1e9, label=formatC(balance / 1e9, digits=1, format="f")),
              vjust=1.6, size=3.6, colour=PALETTE[["muted"]]) +
    geom_hline(yintercept=0, colour="#999999", linewidth=0.4) +
    geom_line(data=lines, aes(year, fob / 1e9, colour=flow), linewidth=1.1) +
    geom_point(data=lines, aes(year, fob / 1e9, colour=flow), size=2.8, shape=21, fill="white", stroke=1.4) +
    geom_text(data=ends, aes(year + 0.12, fob / 1e9, label=txt, colour=flow), hjust=0, size=3.8,
              lineheight=0.9, fontface="bold") +
    annotate("text", x=max(years) + 0.38, y=a$balance$balance[a$balance$year==max(years)] / 1e9 / 2, hjust=0,
             size=3.8, fontface="bold", lineheight=0.9, colour=PALETTE[["muted"]],
             label=paste0("Balance\n", bn(a$balance$balance[a$balance$year==max(years)]))) +
    scale_colour_manual(values=PALETTE, guide="none") +
    scale_x_continuous(breaks=years, expand=expansion(add=c(0.4, 0.9))) +
    scale_y_continuous(labels=function(x) paste0(x), breaks=seq(-10, 16, 2)) +
    labs(title=titles$flows,
         subtitle=paste0("Brazilian exports to and imports from Germany, and the bilateral balance, ",
                         min(years), "\u2013", max(years), " (US$ billion)"),
         x=NULL, y=NULL, caption=tag) + theme_trade()

  # 2. Composition -----------------------------------------------------------
  comp <- a$shares |> filter(year==end_year) |> group_by(flow) |>
    mutate(rank=min_rank(desc(fob)), group=if_else(rank <= 6, sh2, "Other")) |>
    group_by(flow, group) |> summarise(share=sum(share), fob=sum(fob), .groups="drop") |>
    mutate(name=if_else(group=="Other", "All other chapters", name_of(group)),
           order=if_else(group=="Other", -1, share),
           name=fct_reorder(paste0(name, "___", flow), order))
  f2 <- ggplot(comp, aes(share, name, fill=flow)) +
    geom_col(width=0.72) +
    geom_text(aes(label=paste0(scales::percent(share, accuracy=1), "  ", bn(fob))),
              hjust=-0.05, size=3.5, colour=PALETTE[["ink"]]) +
    facet_wrap(~ factor(paste0(if_else(flow=="Exports", "Exports to Germany: ", "Imports from Germany: "),
                               bn(ave(fob, flow, FUN=sum))) |> fct_relevel(\(l) sort(l))), scales="free_y") +
    scale_y_discrete(labels=function(x) sub("___.*$", "", x)) + scale_fill_manual(values=PALETTE, guide="none") +
    scale_x_continuous(labels=scales::percent, breaks=seq(0, 1, 0.1), expand=expansion(mult=c(0, 0.75))) +
    coord_cartesian(clip="off") +
    labs(title=paste0(titles$composition, " (", end_year, ")"),
         subtitle="Six largest HS2 product chapters in each direction, share of the flow's value",
         x=NULL, y=NULL, caption=tag) +
    theme_trade() + theme(panel.grid.major.y=element_blank(), strip.clip="off",
                          panel.grid.major.x=element_line(colour=PALETTE[["grid"]], linewidth=0.4))

  # 3. Concentration ---------------------------------------------------------
  conc <- a$concentration |> pivot_longer(c(HHI, CR5), names_to="metric", values_to="value") |>
    mutate(metric=factor(metric, c("CR5", "HHI"),
                         c("CR5: share of the five largest chapters", "HHI: sum of squared chapter shares (0\u20131)")))
  conc_end <- conc |> filter(year==max(year))
  f3 <- ggplot(conc, aes(year, value, colour=flow)) +
    geom_line(linewidth=1.1) +
    geom_point(size=2.6, shape=21, fill="white", stroke=1.3) +
    geom_text(data=conc_end, aes(label=paste0(flow, " ", formatC(value, digits=2, format="f"))),
              hjust=-0.15, size=3.6, fontface="bold", show.legend=FALSE) +
    facet_wrap(~ metric, scales="free_y") +
    scale_colour_manual(values=PALETTE, guide="none") +
    scale_x_continuous(breaks=years, expand=expansion(add=c(0.2, 1.4))) +
    scale_y_continuous(limits=c(0, NA), expand=expansion(mult=c(0, 0.08))) +
    labs(title=titles$concentration,
         subtitle="Product concentration across HS2 chapters, by year and flow; higher = more concentrated",
         x=NULL, y=NULL, caption=tag) + theme_trade()

  # 4. Contributions ---------------------------------------------------------
  top <- head(a$changes$sh2, 10)
  total <- sum(a$changes$contribution)
  contrib <- a$changes |> mutate(group=if_else(sh2 %in% top, sh2, "Other")) |>
    group_by(group) |> summarise(contribution=sum(contribution), dX=sum(Exports), dM=sum(Imports),
                                 .groups="drop") |>
    mutate(name=if_else(group=="Other", "All other chapters (net)", name_of(group)),
           how=case_when(group=="Other" ~ "",
                         abs(dX) >= abs(dM) ~ if_else(dX > 0, "exports up", "exports down"),
                         TRUE ~ if_else(dM > 0, "imports up", "imports down")),
           name=if_else(how=="", name, paste0(name, " (", how, ")")),
           order=if_else(group=="Other", -Inf, abs(contribution)),
           sign=if_else(contribution >= 0, "positive", "negative"))
  contrib <- bind_rows(contrib, tibble(name="Change in bilateral balance", contribution=total,
                                       order=Inf, sign="total")) |>
    mutate(name=fct_reorder(name, order))
  lim <- max(abs(contrib$contribution)) / 1e9
  f4 <- ggplot(contrib, aes(contribution / 1e9, name, fill=sign)) +
    geom_col(width=0.7) + geom_vline(xintercept=0, colour="#999999", linewidth=0.4) +
    geom_text(aes(label=sprintf("%+.2f", contribution / 1e9),
                  hjust=if_else(contribution >= 0, -0.15, 1.15)), size=3.5, colour=PALETTE[["ink"]]) +
    scale_fill_manual(values=c(positive=PALETTE[["positive"]], negative=PALETTE[["negative"]],
                               total="#4d4d4d"), guide="none") +
    scale_x_continuous(limits=c(-lim, lim) * 1.25, labels=function(x) sprintf("%+.1f", x)) +
    labs(title=titles$contributions,
         subtitle=paste0("Contribution of each HS2 chapter to the change in Brazil's balance with Germany, ",
                         base_year, " to ", end_year, " (US$ billion)\n",
                         "Blue improves Brazil's balance (higher exports or lower imports); red worsens it"),
         x=NULL, y=NULL, caption=tag) +
    theme_trade() + theme(panel.grid.major.y=element_blank(),
                          panel.grid.major.x=element_line(colour=PALETTE[["grid"]], linewidth=0.4))

  plots <- list(flows=f1, composition=f2, concentration=f3, contributions=f4)
  sizes <- list(flows=c(11, 6.2), composition=c(12, 5.6), concentration=c(11, 5.4), contributions=c(11, 6.6))
  iwalk(plots, ~ggsave(file.path(out, paste0(.y, ".png")), .x, width=sizes[[.y]][1], height=sizes[[.y]][2],
                       dpi=200, bg="white"))
  invisible(plots)
}
