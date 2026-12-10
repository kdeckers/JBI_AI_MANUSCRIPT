PROJECT_DIR <- "C:/Users/kdeck/Desktop/AI_FIXED"
if (PROJECT_DIR == "CHANGE_ME_TO_YOUR_PROJECT_FOLDER") {
  stop("Edit PROJECT_DIR near the top of this script before running.")
}
setwd(PROJECT_DIR)
QUADAS_FILE <- "201250317_RoB_Quadas.xlsx"
JBI_FILE    <- "20250315_OI_ROB.xlsx"
OUTPUT_DIR  <- file.path(PROJECT_DIR, "publication_results")
DIRS <- file.path(OUTPUT_DIR, c("excel", "figures", "audit", "csv"))
invisible(lapply(c(OUTPUT_DIR, DIRS), dir.create, recursive = TRUE,
                 showWarnings = FALSE))
STOP_IF_JBI_IS_NOT_13 <- FALSE
BOOT_REPS <- 10000L
SEED <- 20261025L
ALPHA <- 0.05
LLMS <- c("ChatGPT", "Claude", "Gemini", "Sonar")
set.seed(SEED)

packages <- c("readxl", "dplyr", "tidyr", "purrr", "tibble", "stringr",
              "ggplot2", "openxlsx", "scales", "svglite")
missing_packages <- packages[!vapply(packages, requireNamespace,
                                     logical(1), quietly = TRUE)]
if (length(missing_packages)) install.packages(missing_packages,
                                                repos = "https://cloud.r-project.org")
invisible(lapply(packages, library, character.only = TRUE))

stopifnot(file.exists(QUADAS_FILE), file.exists(JBI_FILE))
source_info <- tibble::tibble(
  dataset = c("QUADAS-2", "JBI"), filename = c(QUADAS_FILE, JBI_FILE),
  md5 = unname(tools::md5sum(c(QUADAS_FILE, JBI_FILE))),
  imported_sheet = "Blad1")
required_cols <- c("data_point_id", "study_id", "domain", "reviewer",
                   "is_goldstandard", "judgement", "judgement_coding")
read_and_standardise <- function(filename, dataset) {
  x <- readxl::read_excel(filename, sheet = "Blad1", col_types = "text")
  stopifnot(all(required_cols %in% names(x)))
  x <- x |>
    dplyr::mutate(dplyr::across(dplyr::all_of(required_cols),
                                ~ trimws(as.character(.x)))) |>
    dplyr::mutate(
      dataset = dataset,
      reviewer = dplyr::case_when(
        tolower(reviewer) == "human" ~ "Human",
        toupper(reviewer) %in% c("GPT", "CHATGPT") ~ "ChatGPT",
        toupper(reviewer) == "CLAUDE" ~ "Claude",
        toupper(reviewer) == "GEMINI" ~ "Gemini",
        toupper(reviewer) == "SONAR" ~ "Sonar",
        TRUE ~ NA_character_),
      judgement = dplyr::case_when(
        tolower(gsub("[[:space:]_-]", "", judgement)) == "notapplicable" ~ "Not applicable",
        tolower(judgement) == "yes" ~ "Yes",
        tolower(judgement) == "no" ~ "No",
        tolower(judgement) == "unclear" ~ "Unclear",
        tolower(judgement) == "low" ~ "Low",
        tolower(judgement) == "high" ~ "High",
        TRUE ~ NA_character_))
  x
}
quadas_raw <- read_and_standardise(QUADAS_FILE, "QUADAS-2")
jbi_raw <- read_and_standardise(JBI_FILE, "JBI")
raw <- dplyr::bind_rows(quadas_raw, jbi_raw)

valid_domains <- list(
  "QUADAS-2" = c("patient_selection", "index_test", "reference_standard",
                 "flow_and_timing"),
  "JBI" = c("demographics", "history", "clinical_condition", "diagnostics",
            "intervention", "post_intervention", "advserse_events", "lessons_clear"))

valid_answers <- list("QUADAS-2" = c("Low", "High", "Unclear"),
                      "JBI" = c("Yes", "No", "Unclear", "Not applicable"))
if (anyNA(raw[, c("dataset", "study_id", "domain", "reviewer", "judgement")]))
  stop("Missing or unrecognised identifiers, reviewers or judgements found.")
if (any(raw$study_id == "") || any(raw$domain == ""))
  stop("Blank study/domain identifiers found.")
if (any(!raw$reviewer %in% c("Human", LLMS))) stop("Unexpected reviewer.")
for (d in names(valid_domains)) {
  xd <- dplyr::filter(raw, dataset == d)
  if (any(!xd$domain %in% valid_domains[[d]])) stop("Unknown domain: ", d)
  if (any(!xd$judgement %in% valid_answers[[d]])) stop("Unknown rating: ", d)
}
duplicates <- raw |>
  dplyr::count(dataset, study_id, domain, reviewer, name = "n") |>
  dplyr::filter(n != 1L)
if (nrow(duplicates)) stop("Repeated study-domain-reviewer keys found.")

expected <- raw |>
  dplyr::distinct(dataset, study_id) |>
  dplyr::mutate(domain = purrr::map(dataset, ~ valid_domains[[.x]])) |>
  tidyr::unnest(domain) |>
  tidyr::crossing(reviewer = c("Human", LLMS))
absent <- dplyr::anti_join(expected, raw,
                          by = c("dataset", "study_id", "domain", "reviewer"))
if (nrow(absent)) stop("Missing planned ratings; inspect missing combinations.")

if (any((raw$reviewer == "Human") != (raw$is_goldstandard == "1")))
  stop("is_goldstandard flag conflicts with reviewer identity.")
code_map <- list("QUADAS-2" = c(Low = "0", Unclear = "1", High = "2"),
                 "JBI" = c(No = "0", Unclear = "1", Yes = "2",
                            "Not applicable" = "3"))
for (d in names(code_map)) {
  x <- dplyr::filter(raw, dataset == d)
  if (any(unname(code_map[[d]][x$judgement]) != x$judgement_coding))
    stop("Judgement code/label inconsistency in ", d)
}
study_counts <- raw |>
  dplyr::distinct(dataset, study_id) |>
  dplyr::count(dataset, name = "studies")
message("ACTUAL STUDY COUNTS: ", paste(study_counts$dataset,
         study_counts$studies, collapse = "; "))
if (STOP_IF_JBI_IS_NOT_13 && study_counts$studies[study_counts$dataset == "JBI"] != 13L)
  stop("The JBI workbook contains 14 studies, not the 13 specified previously.")
validation <- raw |>
  dplyr::group_by(dataset, reviewer) |>
  dplyr::summarise(studies = dplyr::n_distinct(study_id),
                   domains = dplyr::n_distinct(domain),
                   ratings = dplyr::n(), .groups = "drop")

human <- raw |>
  dplyr::filter(reviewer == "Human") |>
  dplyr::transmute(dataset, study_id, domain,
                   human_judgement = judgement)
paired <- raw |>
  dplyr::filter(reviewer != "Human") |>
  dplyr::left_join(human, by = c("dataset", "study_id", "domain")) |>
  dplyr::mutate(match = as.integer(judgement == human_judgement),
                reviewer = factor(reviewer, levels = LLMS))
stopifnot(!anyNA(paired$human_judgement), !anyNA(paired$match))
paired <- dplyr::mutate(paired, reviewer = as.character(reviewer))

agreement_stats <- function(x, labels) {
  n <- nrow(x)
  if (!n) return(tibble::tibble(n = 0L, agreements = NA_integer_,
       agreement = NA_real_, kappa = NA_real_, ac1 = NA_real_))
  a <- factor(x$human_judgement, levels = labels)
  b <- factor(x$judgement, levels = labels)
  if (anyNA(a) || anyNA(b)) stop("Unknown category within agreement_stats.")
  tab <- table(a, b)
  observed <- sum(diag(tab)) / n
  p_a <- rowSums(tab) / n
  p_b <- colSums(tab) / n
  p_e_k <- sum(p_a * p_b)
  kap <- if ((1 - p_e_k) < 1e-12) NA_real_ else
    (observed - p_e_k) / (1 - p_e_k)

  q <- length(labels)
  pi <- (rowSums(tab) + colSums(tab)) / (2 * n)
  p_e_ac1 <- sum(pi * (1 - pi)) / (q - 1)
  ac1 <- if ((1 - p_e_ac1) < 1e-12) NA_real_ else
    (observed - p_e_ac1) / (1 - p_e_ac1)
  tibble::tibble(n = n, agreements = sum(diag(tab)),
                 agreement = observed, kappa = kap, ac1 = ac1)
}

cluster_boot <- function(x, labels, reps = BOOT_REPS) {
  ids <- unique(x$study_id)
  blocks <- split(x, factor(x$study_id, levels = ids))
  mat <- matrix(NA_real_, nrow = reps, ncol = 3L)
  colnames(mat) <- c("agreement", "kappa", "ac1")
  for (i in seq_len(reps)) {
    xx <- dplyr::bind_rows(blocks[sample.int(length(ids), length(ids), replace = TRUE)])
    z <- agreement_stats(xx, labels)
    mat[i, ] <- unlist(z[1, c("agreement", "kappa", "ac1")], use.names = FALSE)
  }
  out <- list()
  for (s in colnames(mat)) {
    ok <- mat[is.finite(mat[, s]), s]
    out[[paste0(s, "_lower")]] <- if(length(ok) >= reps / 2) unname(quantile(ok, .025)) else NA_real_
    out[[paste0(s, "_upper")]] <- if(length(ok) >= reps / 2) unname(quantile(ok, .975)) else NA_real_
    out[[paste0(s, "_valid_boot")]] <- length(ok)
  }
  tibble::as_tibble(out)
}

main_rows <- list()
for (d in names(valid_answers)) for (m in LLMS) {
  xx <- dplyr::filter(paired, dataset == d, reviewer == m)
  a <- agreement_stats(xx, valid_answers[[d]])
  b <- cluster_boot(xx, valid_answers[[d]])
  main_rows[[paste(d,m)]] <- dplyr::bind_cols(
    tibble::tibble(dataset = d, model = m,
                   studies = dplyr::n_distinct(xx$study_id)), a, b)
}
main <- dplyr::bind_rows(main_rows)

domain_results <- paired |>
  dplyr::group_by(dataset, reviewer, domain) |>
  dplyr::group_modify(~ {
    d <- .y$dataset[[1]]
    z <- agreement_stats(.x, valid_answers[[d]])
    ct <- stats::binom.test(z$agreements, z$n, conf.level = 0.95)$conf.int
    dplyr::mutate(z, agreement_lower = ct[[1]], agreement_upper = ct[[2]])
  }) |>
  dplyr::ungroup() |>
  dplyr::rename(model = reviewer)

article_scores <- paired |>
  dplyr::group_by(dataset, study_id, reviewer) |>
  dplyr::summarise(items = dplyr::n(), matched = sum(match),
                   agreement = mean(match), .groups = "drop") |>
  dplyr::rename(model = reviewer)

exact_paired_permutation <- function(differences) {
  differences <- differences[is.finite(differences)]
  n <- length(differences)
  if (n == 0L) return(NA_real_)
  if (n > 20L) stop("Exact enumeration limited to 20 articles.")

  nz <- differences[differences != 0]
  if (!length(nz)) return(1)
  observed <- abs(mean(differences))

  total <- 2^length(nz)
  greater <- 0L
  for (i in 0:(total - 1L)) {
    signs <- ifelse(as.logical(intToBits(i)[seq_along(nz)]), 1, -1)
    test_stat <- abs(sum(signs * nz) / n)
    if (test_stat >= observed - 1e-12) greater <- greater + 1L
  }
  greater / total
}
paired_boot_difference <- function(d, reps = BOOT_REPS) {
  n <- length(d)
  vals <- replicate(reps, mean(sample(d, n, replace = TRUE)))
  unname(stats::quantile(vals, c(.025, .975), na.rm = TRUE))
}
pairwise <- list()
for (d in c("QUADAS-2", "JBI")) {
  ws <- article_scores |>
    dplyr::filter(dataset == d) |>
    tidyr::pivot_wider(id_cols = study_id, names_from = model,
                       values_from = agreement)
  comps <- combn(LLMS, 2, simplify = FALSE)
  for (comp in comps) {
    diff <- ws[[comp[1]]] - ws[[comp[2]]]
    ci <- paired_boot_difference(diff)
    pairwise[[paste(d, paste(comp, collapse = "_"))]] <- tibble::tibble(
      dataset = d, model_a = comp[1], model_b = comp[2],
      studies = length(diff), difference_pp = 100 * mean(diff),
      lower_pp = 100 * ci[1], upper_pp = 100 * ci[2],
      p_raw = exact_paired_permutation(diff))
  }
}
pairwise <- dplyr::bind_rows(pairwise) |>
  dplyr::group_by(dataset) |>
  dplyr::mutate(p_holm = p.adjust(p_raw, method = "holm")) |>
  dplyr::ungroup()

confusion <- paired |>
  dplyr::count(dataset, reviewer, human_judgement, judgement, name = "n") |>
  dplyr::rename(model = reviewer, llm_judgement = judgement) |>
  dplyr::group_by(dataset, model) |>
  dplyr::mutate(percent_all = 100 * n / sum(n)) |>
  dplyr::ungroup()
frequencies <- raw |>
  dplyr::count(dataset, reviewer, judgement, name = "n") |>
  dplyr::group_by(dataset, reviewer) |>
  dplyr::mutate(percent = 100 * n / sum(n)) |>
  dplyr::ungroup()

confusion_full <- purrr::map_dfr(names(valid_answers), function(d) {
  z <- dplyr::filter(paired, dataset == d)
  tidyr::expand_grid(model = LLMS,
                     human_judgement = valid_answers[[d]],
                     llm_judgement = valid_answers[[d]]) |>
    dplyr::left_join(dplyr::rename(dplyr::filter(confusion, dataset == d),
                                   model = model),
                     by = c("model", "human_judgement", "llm_judgement")) |>
    dplyr::mutate(dataset = d, n = tidyr::replace_na(n, 0L)) |>
    dplyr::select(dataset, model, human_judgement, llm_judgement, n)
})

jbi_sensitivity <- list()
for (m in LLMS) {
  x <- paired |>
    dplyr::filter(dataset == "JBI", reviewer == m,
                  human_judgement != "Not applicable",
                  judgement != "Not applicable")
  z <- agreement_stats(x, c("Yes", "No", "Unclear"))
  b <- cluster_boot(x, c("Yes", "No", "Unclear"))
  jbi_sensitivity[[m]] <- dplyr::bind_cols(
    tibble::tibble(model = m,
                   studies_remaining = dplyr::n_distinct(x$study_id),
                   pairs_excluded = sum(paired$dataset == "JBI" &
                                      paired$reviewer == m) - nrow(x)), z, b)
}
jbi_sensitivity <- dplyr::bind_rows(jbi_sensitivity)

show_ci <- function(est, lo, hi, digits = 2) {
  paste0(formatC(est, digits = digits, format = "f"), " (",
         formatC(lo, digits = digits, format = "f"), "–",
         formatC(hi, digits = digits, format = "f"), ")")
}
main_table <- main |>
  dplyr::transmute(Dataset = dataset, Model = model, Studies = studies,
    `Matched/total` = paste0(agreements, "/", n),
    `Agreement %, 95% CI` = show_ci(100*agreement,100*agreement_lower,100*agreement_upper,1),
    `Cohen kappa, 95% CI` = show_ci(kappa,kappa_lower,kappa_upper,2),
    `Gwet AC1, 95% CI` = show_ci(ac1,ac1_lower,ac1_upper,2),
    `Kappa valid bootstraps` = kappa_valid_boot)
domain_table <- domain_results |>
  dplyr::mutate(Agreement = paste0(agreements,"/",n," (",
      formatC(100*agreement, digits=1,format="f"),"%)")) |>
  dplyr::select(Dataset = dataset, Model = model, Domain = domain, Agreement,
                agreement_lower, agreement_upper, kappa, ac1)
pairwise_table <- pairwise |>
  dplyr::mutate(`Difference, pp (95% CI)` = show_ci(difference_pp,lower_pp,upper_pp,1)) |>
  dplyr::select(Dataset = dataset, `Model A` = model_a, `Model B` = model_b,
                `Difference, pp (95% CI)`, `Exact p` = p_raw,
                `Holm-adjusted p` = p_holm)

output_tables <- list(
 "README" = tibble::tibble(Item = c("Interpretation", "Dataset counts",
    "Primary outcome", "CI method", "Pairwise testing", "Multiplicity",
    "No overall scores", "Not-applicable policy", "Precision"),
   Explanation = c("Agreement versus one human, not a gold-standard accuracy study",
    "QUADAS-2: 16 studies; JBI: 14 studies (uploaded file, not 13)",
    "Exact agreement across all domains/questions per model",
    "10,000 article-cluster bootstrap draws for pooled estimates",
    "Exact two-sided paired article-level label permutation",
    "Holm correction of six pairs separately for each dataset",
    "Overall assessment/applicability/signalling ratings absent from source files",
    "JBI N/A retained in primary analysis; pairwise exclusion sensitivity",
    "Full precision in numerical sheets; manuscript displays rounded")),
 "Table1_Main" = main_table,
 "Table2_Domains" = domain_table,
 "Table3_ModelTests" = pairwise_table,
 "Main_Numeric" = main,
 "Domain_Numeric" = domain_results,
 "Pairwise_Numeric" = pairwise,
 "JBI_NA_Sensitivity" = jbi_sensitivity,
 "Article_Scores" = article_scores,
 "Confusion_Matrices" = confusion_full,
 "Rating_Frequencies" = frequencies,
 "Matched_Ratings" = paired |>
    dplyr::select(dataset, study_id, domain, reviewer, human_judgement,
                  judgement, match),
 "Validation" = validation,
 "Source_Files" = source_info)
wb <- openxlsx::createWorkbook()
for (s in names(output_tables)) {
  openxlsx::addWorksheet(wb, s)
  openxlsx::writeData(wb, s, output_tables[[s]], withFilter = TRUE)
  openxlsx::freezePane(wb, s, firstRow = TRUE)
  openxlsx::setColWidths(wb, s, cols = seq_along(output_tables[[s]]),
                         widths = "auto")
  openxlsx::addStyle(wb, s, openxlsx::createStyle(
    fgFill = "#17324D", fontColour = "#FFFFFF", textDecoration = "bold"),
    rows = 1, cols = seq_along(output_tables[[s]]), gridExpand = TRUE)
}
openxlsx::saveWorkbook(wb,
  file.path(OUTPUT_DIR,"excel","LLM_ROB_publication_results.xlsx"),
  overwrite = TRUE)
for (s in names(output_tables)) utils::write.csv(output_tables[[s]],
  file.path(OUTPUT_DIR,"csv",paste0(s,".csv")), row.names = FALSE, na = "")

plot_theme <- ggplot2::theme_classic(base_size = 10) +
  ggplot2::theme(
    panel.grid = ggplot2::element_blank(),
    plot.title = ggplot2::element_text(face = "bold", size = 10),
    strip.background = ggplot2::element_blank(),
    legend.position = "bottom", plot.background = ggplot2::element_rect(
      fill = "white", colour = NA))
cols <- c(ChatGPT = "#0072B2", Claude = "#D55E00",
          Gemini = "#009E73", Sonar = "#CC79A7")
export_plot <- function(p, name, width_mm = 178, height_mm = 115) {
  base <- file.path(OUTPUT_DIR, "figures", name)
  ggplot2::ggsave(paste0(base, ".pdf"), p, width = width_mm,
                   height = height_mm, units = "mm", device = "pdf")
  ggplot2::ggsave(paste0(base, ".svg"), p, width = width_mm,
                   height = height_mm, units = "mm")
  ggplot2::ggsave(paste0(base, ".tiff"), p, width = width_mm,
                   height = height_mm, units = "mm", dpi = 1200,
                   compression = "lzw", bg = "white")
  ggplot2::ggsave(paste0(base, "_preview.png"), p, width = width_mm,
                   height = height_mm, units = "mm", dpi = 200, bg = "white")
}

p1 <- main |>
  ggplot2::ggplot(ggplot2::aes(x = model, y = 100*agreement,
                      colour = model)) +
  ggplot2::geom_pointrange(ggplot2::aes(ymin = 100*agreement_lower,
                                      ymax = 100*agreement_upper), linewidth = .55) +
  ggplot2::facet_wrap(~ dataset, nrow = 1) +
  ggplot2::coord_cartesian(ylim = c(0, 100)) +
  ggplot2::scale_colour_manual(values = cols, guide = "none") +
  ggplot2::labs(x = NULL, y = "Exact agreement with human reviewer (%)",
    title = "Human–LLM agreement by assessment instrument") + plot_theme
export_plot(p1, "Figure1_overall_agreement", 178, 95)

p2 <- domain_results |>
  ggplot2::ggplot(ggplot2::aes(x = domain, y = 100*agreement,
                              colour = model, group = model)) +
  ggplot2::geom_point(position = ggplot2::position_dodge(width = .6), size = 1.9) +
  ggplot2::facet_wrap(~ dataset, scales = "free_x", ncol = 1) +
  ggplot2::scale_colour_manual(values = cols) +
  ggplot2::coord_flip(ylim = c(0, 100)) +
  ggplot2::labs(x = NULL, y = "Exact agreement (%)", colour = "LLM",
    title = "Agreement for individual domains and questions") + plot_theme
export_plot(p2, "Figure2_item_agreement", 178, 175)

p3 <- pairwise |>
  dplyr::mutate(contrast = paste(model_a, "vs", model_b)) |>
  ggplot2::ggplot(ggplot2::aes(x = contrast, y = difference_pp)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey40", linetype = 2) +
  ggplot2::geom_pointrange(ggplot2::aes(ymin = lower_pp, ymax = upper_pp),
                            colour = "#17324D") +
  ggplot2::facet_wrap(~ dataset, ncol = 1) +
  ggplot2::coord_flip() +
  ggplot2::labs(x = NULL, y = "Difference in agreement (percentage points)",
    title = "Paired differences in agreement between LLMs") + plot_theme
export_plot(p3, "Figure3_pairwise_differences", 178, 155)

p4 <- dplyr::filter(confusion_full, dataset == "QUADAS-2") |>
  ggplot2::ggplot(ggplot2::aes(x = human_judgement,
             y = llm_judgement, fill = n)) +
  ggplot2::geom_tile(colour = "white", linewidth = .5) +
  ggplot2::geom_text(ggplot2::aes(label = n), size = 3) +
  ggplot2::facet_wrap(~ model, nrow = 1) +
  ggplot2::scale_fill_gradient(low = "white", high = "#21618C") +
  ggplot2::labs(x = "Human category", y = "LLM category", fill = "Count",
    title = "QUADAS-2: confusion matrices by model") +
  ggplot2::coord_equal() + plot_theme
export_plot(p4, "Figure4_QUADAS_confusion", 178, 78)
p5 <- dplyr::filter(confusion_full, dataset == "JBI") |>
  ggplot2::ggplot(ggplot2::aes(x = human_judgement,
             y = llm_judgement, fill = n)) +
  ggplot2::geom_tile(colour = "white", linewidth = .5) +
  ggplot2::geom_text(ggplot2::aes(label = n), size = 3) +
  ggplot2::facet_wrap(~ model, nrow = 1) +
  ggplot2::scale_fill_gradient(low = "white", high = "#21618C") +
  ggplot2::labs(x = "Human category", y = "LLM category", fill = "Count",
    title = "JBI: confusion matrices by model") +
  ggplot2::coord_equal() + plot_theme
export_plot(p5, "Figure5_JBI_confusion", 178, 90)

capture.output(sessionInfo(), file = file.path(OUTPUT_DIR,"audit","R_sessionInfo.txt"))
writeLines(c(
 "FIGURE LEGENDS / ALT TEXT — EDIT FOR FINAL MANUSCRIPT",
 "Figure 1. Exact domain/item-level agreement between each LLM and the human reviewer, with 95% article-cluster bootstrap CIs. QUADAS-2: 16 studies; JBI: 14 reports.",
 "Alt text: Two panels compare four language models by percentage agreement with a human; vertical whiskers represent confidence intervals.",
 "Figure 2. Observed agreement by QUADAS-2 domain and JBI checklist item. Descriptive exploratory estimates; small n per item.",
 "Alt text: Dot plots show percentage agreement for each checklist component and model.",
 "Figure 3. Pairwise mean article-level agreement differences, with 95% article-cluster bootstrap confidence intervals; see Excel Table 3 for Holm-adjusted exact permutation p-values.",
 "Alt text: Six comparisons per checklist, with point estimates and intervals surrounding a zero-difference reference.",
 "Figure 4. QUADAS-2 confusion matrices (human columns versus LLM rows), including concordant and discordant categorical judgments.",
 "Alt text: Four three-by-three heatmaps compare Low, High and Unclear ratings.",
 "Figure 5. JBI confusion matrices (human columns versus LLM rows), including Not applicable ratings.",
 "Alt text: Four four-by-four heatmaps compare Yes, No, Unclear and Not applicable ratings.",
 "SOURCE: Bioinformatics author instructions: https://academic.oup.com/bioinformatics/pages/author-guidelines",
 "SOURCE: BMJ Author Hub: https://authors.bmj.com/writing-and-formatting/formatting-your-paper/",
 "CHECK: Journal-specific manuscript type, figure embedding, LLM-use declaration, accessibility and data availability requirements before submission.",
 "CAUTION: Exact permutation tests require article-level label exchangeability under null; non-significance cannot establish equivalence.",
 "CAUTION: JBI had 14 rather than 13 unique reports in supplied source workbook.",
 "CAUTION: Percentile bootstrap may be unstable for small n and rarely observed classes; report raw counts and valid draw counts."
), con = file.path(OUTPUT_DIR,"audit","Figure_legends_and_submission_notes.txt"))
writeLines(c("SUCCESS: Output saved to publication_results/",
 "Excel: excel/LLM_ROB_publication_results.xlsx",
 "Figures: figures/*.pdf, *.svg, *.tiff, *_preview.png",
 "Audit: audit/; CSV: csv/"))
message("Completed. See: ", OUTPUT_DIR)
