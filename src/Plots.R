here::i_am("src/Plots.R")
library(dplyr)
library(ggplot2)
library(grid, include.only = "unit")
library(knitr)
library(jsonlite, include.only = "fromJSON")
library(readr)
library(stringr)
library(withr)

source(here::here("src/FrameRelations.R"), local = TRUE)

heatmap_gap_layers <- function() {
  list(
    geom_tile(color = "white"),
    geom_text(
      aes(
        label = count,
        color = coalesce(abs(difference) >= 0.65, FALSE)
      ),
      size = 3.1
    ),
    scale_color_manual(values = c("FALSE" = "#192a33", "TRUE" = "white"), guide = "none"),
    scale_fill_gradient2(
      low = "#a13d36", mid = "#fbfaf7", high = "#12657a", limits = c(-1, 1),
      na.value = "grey80", labels = function(x) sprintf("%+g pp", x * 100)
    ),
    guides(fill = guide_colourbar(barwidth = unit(3, "in"), title.position = "top")),
    labs(fill = "Gap versus other prefixes (percentage points)")
  )
}

heatmap_column_labels <- function(totals) {
  labels <- str_wrap(gsub("_", " ", names(totals), fixed = TRUE), width = 16)
  setNames(sprintf("%s\n(n = %d)", labels, totals), names(totals))
}

plot_and_sum <- function(counts, plot_path, title) {
  n <- sum(counts)
  simulations <- 99999L
  seed <- 42L
  test_counts <- counts[rowSums(counts) > 0L, colSums(counts) > 0L, drop = FALSE]
  summary <- tibble(
    n = n, cramers_v = NA_real_, chi_sq = NA_real_, p_value = NA_real_,
    simulations = NA_integer_, seed = NA_integer_
  )
  if (all(dim(test_counts) >= 2L)) {
    test <- with_seed(seed, chisq.test(test_counts, simulate.p.value = TRUE, B = simulations))
    summary$chi_sq <- unname(test$statistic)
    summary$cramers_v <- sqrt(summary$chi_sq / (n * (min(dim(test_counts)) - 1L)))
    summary$p_value <- test$p.value
    summary$simulations <- simulations
    summary$seed <- seed
  }

  if (!n) {
    empty_plot <- ggplot() +
      labs(title = title, subtitle = "No completed word annotations in this subset.") +
      theme_void()
    ggsave(plot_path, empty_plot, width = 8, height = 3)
    return(summary)
  }

  plot_counts <- counts[rowSums(counts) > 0L, , drop = FALSE]
  totals <- rowSums(plot_counts)
  prefix_labels <- setNames(sprintf("%s (n = %d)", names(totals), totals), names(totals))
  subtitle <- if (is.na(summary$p_value)) {
    sprintf("N = %d. At least two observed prefixes and categories are needed for the test.", n)
  } else {
    sprintf("N = %d | Cramér's V = %.3f | Monte Carlo p = %s",
            n, summary$cramers_v, format.pval(summary$p_value, digits = 3))
  }
  plot_data <- as.data.frame(as.table(plot_counts), responseName = "count") |>
    group_by(category) |>
    mutate(
      prefix_n = unname(totals[as.character(prefix)]),
      difference = count / prefix_n - (sum(count) - count) / na_if(n - prefix_n, 0)
    ) |>
    ungroup()
  plot <- ggplot(plot_data, aes(x = category, y = prefix, fill = difference)) +
    heatmap_gap_layers() +
    scale_x_discrete(position = "top", labels = heatmap_column_labels(colSums(plot_counts))) +
    scale_y_discrete(limits = rev(names(totals)), labels = prefix_labels) +
    theme_minimal() +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          axis.title.x.top = element_text(margin = margin(b = 8)),
          axis.text.x = element_text(size = 9, lineheight = 0.95, margin = margin(b = 6))) +
    labs(
      title = title, subtitle = subtitle, x = "FrameNet category", y = NULL,
      caption = paste(
        "Tiles show word counts.",
        if (length(totals) == 1L) "Grey indicates no other-prefix comparison." else ""
      )
    )

  ggsave(plot_path, plot, width = max(8, 1.8 + ncol(plot_counts)),
         height = max(4, 2.7 + 0.27 * nrow(plot_counts)))
  summary
}

inheritance_contrasts <- function(words, families, relation = "Inheritance") {
  prefixes <- sort(unique(words$prefix))
  totals <- tabulate(match(words$prefix, prefixes), length(prefixes))
  other_totals <- nrow(words) - totals
  bind_rows(lapply(names(families), function(family) {
    members <- words$frame_id %in% families[[family]]
    counts <- tabulate(match(words$prefix[members], prefixes), length(prefixes))
    other_counts <- sum(members) - counts
    share <- counts / totals
    other_share <- other_counts / na_if(other_totals, 0L)
    frames_by_prefix <- split(words$frame[members], words$prefix[members])
    contributing_frames <- vapply(prefixes, function(prefix) {
      frame_counts <- sort(table(frames_by_prefix[[prefix]]), decreasing = TRUE)
      paste(sprintf("%s (%d)", names(frame_counts), as.integer(frame_counts)), collapse = "; ")
    }, character(1), USE.NAMES = FALSE)
    tibble(
      prefix = prefixes, family = rep(family, length(prefixes)), n = totals,
      relation = rep(relation, length(prefixes)),
      count = counts, share = share, other_n = other_totals, other_count = other_counts,
      other_share = other_share, difference = share - other_share,
      contributing_frames = contributing_frames
    )
  }))
}

write_inheritance_heatmaps <- function(correspondences, families, plot_dir) {
  titles <- c(perfective = "Inheritance families among perfective words",
              perfective_and_uncertain = "Inheritance families including uncertain words")
  for (name in names(titles)) {
    contrasts <- correspondences[correspondences$subset == name, ]
    prefix_totals <- distinct(contrasts, prefix, n)
    prefix_labels <- setNames(sprintf("%s (n = %d)", prefix_totals$prefix, prefix_totals$n),
                              prefix_totals$prefix)
    family_totals <- distinct(contrasts, family, total = count + other_count)
    family_labels <- heatmap_column_labels(setNames(family_totals$total, family_totals$family))
    plot <- ggplot(contrasts, aes(x = family, y = prefix, fill = difference)) +
      heatmap_gap_layers() +
      scale_x_discrete(position = "top", limits = names(families),
                       labels = family_labels) +
      scale_y_discrete(limits = rev(prefix_totals$prefix), labels = prefix_labels) +
      theme_minimal() +
      theme(panel.grid = element_blank(), legend.position = "bottom",
            axis.title.x.top = element_text(margin = margin(b = 8)),
            axis.text.x = element_text(size = 9, lineheight = 0.95, margin = margin(b = 6))) +
      labs(title = titles[[name]], x = "FrameNet inheritance family", y = NULL,
           caption = paste("Tiles show word counts. Families can overlap.",
                           "Grey indicates no other-prefix comparison."))
    if (!nrow(contrasts)) {
      plot <- ggplot() +
        labs(title = titles[[name]], subtitle = "No completed word annotations in this subset.") +
        theme_void()
    }
    ggsave(file.path(plot_dir, paste0("inheritance_", name, "_plot.png")), plot,
           width = max(8, 1.8 + length(families)), height = max(4, 2.7 + 0.27 * nrow(prefix_totals)))
  }
}

write_group_tables <- function(correspondences, groups, directory, appendix = FALSE) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  for (family in names(groups)) {
    rows <- filter(correspondences, .data$family == .env$family)
    prefixes <- sort(unique(rows$prefix))
    display <- tibble(prefix = prefixes)
    subset_labels <- c(perfective = "TRUE", perfective_and_uncertain = "Inclusive")
    headings <- "Prefix"
    for (subset_name in names(subset_labels)) {
      subset_rows <- filter(rows, subset == subset_name)
      headings <- c(headings, sprintf("%s (%d/%d)", subset_labels[[subset_name]],
                                     sum(subset_rows$count), sum(subset_rows$n)), "Gap (pp)")
      row_index <- match(prefixes, subset_rows$prefix)
      share <- subset_rows$share[row_index]
      difference <- subset_rows$difference[row_index]
      display[[paste0(subset_name, "_share")]] <- if_else(
        is.na(share), "--",
        sprintf("%d/%d (%.1f%%)", subset_rows$count[row_index],
                subset_rows$n[row_index], 100 * share)
      )
      display[[paste0(subset_name, "_difference")]] <-
        if_else(is.na(difference), "--", sprintf("%+.1f", 100 * difference))
    }
    if (!length(prefixes)) {
      display <- add_row(display, prefix = "No completed words",
                         perfective_share = "--", perfective_difference = "--",
                         perfective_and_uncertain_share = "--",
                         perfective_and_uncertain_difference = "--")
    }
    family_title <- gsub("_", " ", family, fixed = TRUE)
    group_type <- if (appendix) "Curated semantic category" else "FrameNet inheritance family"
    label_prefix <- if (appendix) "category" else "inheritance"
    members <- if (appendix) "category members" else "family members"
    slug <- gsub("[^a-z0-9]+", "-", tolower(family))
    caption <- paste0(
      group_type, ": ", family_title, ". ",
      "Column headings give ", members, " out of all words in each subset. ",
      "The inclusive subset adds uncertain annotations. ",
      "Each share gives the number of ", members, " out of all words with that prefix. ",
      "The gap compares this share with the share among all other prefixes in the same subset."
    )
    latex <- kable(
      display, format = "latex", booktabs = TRUE, align = c("l", "r", "r", "r", "r"),
      col.names = headings,
      caption = caption, label = paste0(label_prefix, "-", slug),
      table.envir = if (appendix) "table*" else "table"
    )
    filename <- if (appendix) slug else family
    writeLines(latex, file.path(directory, paste0(filename, ".tex")))
  }
}

write_statistics_tables <- function(summaries, table_dir) {
  statistics <- bind_rows(summaries)
  display <- transmute(statistics, n, V = round(cramers_v, 3),
                       chi_sq = round(chi_sq, 2), p = format.pval(p_value, digits = 3, na.form = "--"))
  headings <- c("$N$", "$V$", "$\\chi^2$", "$p$")
  for (i in seq_along(summaries)) {
    latex <- kable(display[i, ], "latex", booktabs = TRUE, escape = FALSE,
                   col.names = headings, align = "rrrr")
    writeLines(latex, file.path(table_dir, paste0(names(summaries)[[i]], "_table.tex")))
  }
  display <- mutate(display, subset = c("TRUE", "Inclusive"), .before = 1)
  runs <- unique(na.omit(statistics$simulations))
  seeds <- unique(na.omit(statistics$seed))
  caption <- paste(
    "Prefix by curated semantic category. Inclusive adds uncertain annotations.",
    "V is Cramér's V.",
    if (length(runs)) sprintf("Monte Carlo p-values use %s draws (seed %d).",
                             format(runs, big.mark = ","), seeds) else
      "No test was estimable."
  )
  latex <- kable(display, "latex", booktabs = TRUE, escape = FALSE,
                 col.names = c("Subset", headings), align = "lrrrr",
                 caption = caption, label = "prefix-category-tests")
  writeLines(latex, file.path(table_dir, "annotation_statistics.tex"))
}

write_coverage_table <- function(words, table_dir) {
  summarize_coverage <- function(rows) {
    summarize(rows, inventory = n(), complete = sum(status %in% "Complete"),
              true = sum(status %in% "Complete" & perfective %in% "TRUE"),
              false = sum(status %in% "Complete" & perfective %in% "FALSE"),
              uncertain = sum(status %in% "Complete" & perfective %in% "uncertain"))
  }
  per_prefix <- summarize_coverage(group_by(words, prefix))
  overall <- mutate(summarize_coverage(words), prefix = "Total")
  display <- bind_rows(per_prefix, overall) |>
    transmute(prefix, coverage = sprintf("%d/%d", complete, inventory), true, false, uncertain)
  latex <- kable(
    display, "latex", booktabs = TRUE, align = "lrrrr",
    col.names = c("Prefix", "Done / all", "TRUE", "FALSE", "Unc."),
    caption = paste("Annotation coverage by prefix.",
                    "Done / all gives completed word annotations out of inventory word types.",
                    "Unc. denotes completed annotations marked uncertain."),
    label = "prefix-coverage"
  )
  writeLines(latex, file.path(table_dir, "prefix_coverage.tex"))
}

write_annotation_plots <- function(
    root = here::here(),
    inheritance_roots = c("Self_motion", "Cause_motion", "Transitive_action", "State",
                          "Getting", "Giving", "Perception", "Communication",
                          "Cogitation", "Emotions")) {
  annotations <- load_annotated_words(root)
  unmatched_count <- nrow(annotations$unmatched_annotations)
  if (unmatched_count > 0L) {
    warning(sprintf("%d saved annotations have no matching word in the current inventory.",
                    unmatched_count), call. = FALSE)
  }
  data <- filter(annotations$words, status == "Complete", perfective %in% c("TRUE", "uncertain"))
  frames <- fromJSON(file.path(root, "data/work/framenet_catalog.json"))$frames
  unknown_ids <- setdiff(data$frame_id, as.character(frames$id))
  if (length(unknown_ids)) {
    stop("Frame IDs missing from the catalog: ", paste(unknown_ids, collapse = ", "))
  }
  data$frame <- as.character(frames$name)[match(data$frame_id, as.character(frames$id))]
  category_order <- fromJSON(file.path(root, "data/work/tags.json"))$verb_tag
  if (is.null(frames$category)) frames$category <- rep(NA_character_, length(frames$id))
  categories <- frames$category[match(data$frame_id, as.character(frames$id))]
  categories <- coalesce(na_if(categories, ""), "Ungrouped")
  unknown_categories <- setdiff(categories, c(category_order, "Ungrouped"))
  if (length(unknown_categories)) {
    stop("Frame categories missing from tags.json: ", paste(unknown_categories, collapse = ", "))
  }
  data$category <- factor(categories, levels = c(category_order, "Ungrouped"))
  if (!any(data$category == "Ungrouped")) {
    data$category <- factor(data$category, levels = category_order)
  }

  plot_dir <- file.path(root, "outputs/plots")
  table_dir <- file.path(root, "outputs/tex")
  dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

  subsets <- list(
    perfective = filter(data, perfective == "TRUE"),
    perfective_and_uncertain = data
  )
  titles <- c(perfective = "FrameNet categories among perfective words",
              perfective_and_uncertain = "FrameNet categories including uncertain words")
  summaries <- setNames(lapply(names(subsets), function(name) {
    counts <- with(subsets[[name]], table(prefix, category))
    plot_and_sum(counts, file.path(plot_dir, paste0(name, "_plot.png")), titles[[name]])
  }), names(subsets))
  write_statistics_tables(summaries, table_dir)
  write_coverage_table(annotations$words, table_dir)
  category_groups <- split(data$frame_id, data$category)
  category_rows <- bind_rows(lapply(subsets, inheritance_contrasts, families = category_groups,
                                    relation = "Catalog category"), .id = "subset")
  write_group_tables(category_rows, category_groups, file.path(table_dir, "categories"),
                     appendix = TRUE)

  relation_path <- file.path(root, "data/frRelation.xml")
  if (file.exists(relation_path) && length(inheritance_roots)) {
    relations <- read_frame_relations(relation_path)
    roots <- unique(inheritance_roots)
    families <- setNames(lapply(roots, function(name) inheritance_family_ids(relations, name)), roots)
    correspondences <- bind_rows(lapply(subsets, inheritance_contrasts, families = families),
                                 .id = "subset")
    write_inheritance_heatmaps(correspondences, families, plot_dir)
    write_group_tables(correspondences, families, file.path(table_dir, "inheritance_families"))
    write_csv(correspondences, file.path(root, "outputs/inheritance_correspondences.csv"),
                     na = "")
  } else if (length(inheritance_roots)) {
    warning("Inheritance plots require data/frRelation.xml.", call. = FALSE)
  }
}

write_annotation_plots()
