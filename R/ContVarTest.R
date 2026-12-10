#' Statistical tests for continuous variables split by categories
#'
#' @description
#' The test is selected automatically according to the number of groups and
#' whether observations are paired:
#' \itemize{
#'   \item 2 groups, unpaired: Wilcoxon rank-sum test / Mann-Whitney U test.
#'   \item 2 groups, paired: Wilcoxon signed-rank test.
#'   \item >2 groups, unpaired: Kruskal-Wallis rank-sum test, with Dunn post-hoc tests by default.
#'   \item >2 groups, paired: Friedman rank-sum test, with exact post-hoc tests by default.
#' }
#'
#' The following summary statistics can be computed:
#' `median`, `mean`, `sd`, `min`, `max`, `q1`, `q3`, `n`, and `range`.
#' For paired analyses, the summary statistics will be computed only for
#' complete observations.
#'
#' @param data A base `data.frame` containing the variables to test. Tibbles
#'   are not supported; convert them with `as.data.frame()` before calling the
#'   function.
#' @param variables Character vector with the names of continuous numeric
#'   variables to test. Every named column must exist in `data` and be numeric.
#' @param paired A single logical value. If `TRUE`, observations are treated as
#'   paired or repeated measures across levels of `group`. Defaults to `FALSE`.
#' @param group Character string giving the name of the grouping variable.
#'   This column must exist in `data` and be a factor with at least two observed
#'   levels. Group labels cannot contain the exact substring `" vs "`
#'   (with a space on each side).
#' @param statistic Specifies summary statistics to display for each variable. Default = "\{mean\} (\{sd\})".
#' Format is defined by `gtsummary` package.
#' @param id Character string giving the name of the subject identifier column,
#'   required when `paired = TRUE`. For paired analyses, the column must exist
#'   in `data` and contain a non-missing ID for every row. Defaults to `"ID"`.
#' @param num_dec Decimal number for summary statistics (Default = 2).
#' @param p_adjust_method Method used to adjust omnibus or two-group
#'   p-values across variables. Accepts the methods in `stats::p.adjust.methods`
#'   and uses `"fdr"` when `NULL` (the default).
#'   For post-hoc tests that support a choice of adjustment method, the
#'   same method is applied to the pairwise comparisons within each
#'   variable. Use `"none"` to skip these adjustments.
#'   Nemenyi tests always use their built-in single-step adjustment.
#'   Miller's test uses its own chi-squared reference distribution
#'   without an additional p-value adjustment. For both tests,
#'   `p_adjust_method` still affects which variables qualify for
#'   post-hoc testing through `omnibus_threshold`.
#' @param excel Logical. If `TRUE`, writes the result list to an Excel workbook
#' with one sheet per result table (Default = `FALSE`).
#' @param excel_path Path where you want to save the Excel file (Default "Results.xlsx").
#' @param verbose  Print progress bar and messages (Default=`TRUE`).
#' @param type Choose the posthoc test to perform when `levels(group)>2`.
#' The function supports all the tests from the `PMCMRplus` package,
#' as well as Pairwise Wilcoxon Rank Sum tests and Pairwise Wilcoxon Signed Rank Tests.
#' By default is set the Exact All-Pairs Comparisons Test when `paired=TRUE`,
#' and the Dunn's All-Pairs Rank Comparison Test when `paired=FALSE`.
#' @param omnibus_threshold Threshold below which post-hoc comparisons are
#'   performed, based on the adjusted omnibus p-value. Defaults to `0.1`.
#'
#' @return
#' A named list of data frames. The exact elements depend on the selected test:
#' \describe{
#'   \item{Raw_tests}{Summary statistics and unformatted p-values.}
#'   \item{Form_tests}{Summary statistics and formatted p-values.}
#'   \item{MW or WS _type}{Raw and adjusted p-values; returned for two-group analyses.}
#'   \item{FR or KW _type_p_adjust_method}{Raw and adjusted omnibus p-values
#'   and post-hoc p-values for analyses with more than two groups.}
#' }
#' The last data frame's name includes the test, the post-hoc `type` for
#' analyses with more than two groups, and the resolved `p_adjust_method`.
#' For example, `KW_nemenyi_fdr` contains FDR-adjusted omnibus p-values
#' and single-step Nemenyi p-values.
#' @export
#'
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#'
#' @details
#' For paired analyses, subjects with missing values for a tested variable are
#' removed from that variable-specific analysis to preserve complete pairs or
#' repeated-measure blocks; when performing Wilcoxon's signed rank test, subjects
#' ids must be in the same order across group variable to perform paired analyses
#' correctly.
#' In paired analyses, each subject-group combination may occur only once.
#'
#' For paired analyses involving more than two groups, the Friedman test
#' requires a complete block design, where each subject must have
#' exactly one observation for every level of the grouping variable.
#'
#' Missing subject-group combinations are not allowed, even when the
#' missing observations do not contain any non-`NA` values.
#'
#' A simple way to create a complete block design is:
#'
#' \preformatted{
#' design <- expand.grid(
#'   ID = unique(data$ID),
#'   group = unique(data$group)
#' )
#'
#' data_complete <- dplyr::left_join(
#'   design,
#'   data,
#'   by = c("ID", "group")
#' )
#' }
#'
#' This operation creates all expected subject-group combinations and
#' makes any missing observations explicit, allowing them to be identified
#' and handled before running the analysis.
#'
#' By default, each variable is analysed using all available observations.
#' Consequently, the number of observations may differ across variables
#' depending on their missingness patterns.
#'
#' If you want all variables to be analysed using the same set of complete
#' observations, you can remove rows containing at least one missing value
#' before calling the function by passing \code{na.omit(data)} as the \code{data}
#' argument. For example:
#'
#' \preformatted{
#' cont_var_test(
#'   data = na.omit(your_data),
#'   variables = c("var1", "var2", "var3"),
#'   group = "group"
#' )
#' }
#' 
#' \if{html}{
#' \figure{cont-var-test-flow.pdf}{options: width="100\%" alt="cont_var_test function workflow"}
#' }
#' 
#' @references
#' Eisinga R, Heskes T, Pelzer B, Te Grotenhuis M. (2017) \emph{\href{https://doi.org/10.1186/s12859-017-1486-2}{Exact p-values for pairwise comparison of Friedman rank sums, with application to comparing classifiers}}. BMC Bioinformatics.
#' @author Stefano Bergamini, Luca Lalli, Jessica Gliozzo
#'
#' @examples
#' mtcars$vs <- factor(mtcars$vs)
#' cont_var_test(data = mtcars, variables = c('mpg', 'disp'), group = 'vs',
#' paired = FALSE, verbose = FALSE)
#'
#' mtcars$cyl <- factor(mtcars$cyl)
#' cont_var_test(data = mtcars, variables = c('mpg', 'disp'), group = 'cyl',
#' paired = FALSE, verbose = FALSE)
cont_var_test <- function(data,
                          variables,
                          paired = FALSE,
                          group,
                          type = NULL,
                          statistic = "{mean} ({sd})",
                          id = "ID",
                          num_dec = 2,
                          omnibus_threshold = 0.1,
                          p_adjust_method = NULL,
                          excel = FALSE,
                          excel_path = "Results.xlsx",
                          verbose = TRUE) {

  # Check p_adjust_method argument validity
  if (is.null(p_adjust_method)) {
    p_adjust_method = "fdr"
  }

  if (!is.character(p_adjust_method) || length(p_adjust_method) != 1L ||
      is.na(p_adjust_method) || !p_adjust_method %in% stats::p.adjust.methods) {
    stop(
      "'p_adjust_method' must be one of: ",
      paste(stats::p.adjust.methods, collapse = ", "),
      call. = FALSE
    )
  }

  # Record start time for progress bar
  start_time <- Sys.time()

  # Initialize list to store results
  res <- list()

  # Accept only objects of class dataframe as input
  if (!is.data.frame(data)) {
    stop("'data' must be a data frame.", call. = FALSE)
  }

  # Check if data is a tibble
  if (inherits(data, "tbl_df")) {
    stop(
      "'data' must be a base data.frame; tibbles are not supported. ",
      "Convert it with as.data.frame().",
      call. = FALSE
    )
  }

  # Check if paired is a single logical value
  if (!is.logical(paired) || length(paired) != 1L || is.na(paired)) {
    stop("'paired' must be a single TRUE or FALSE value.", call. = FALSE)
  }

  # Check if variables is a non-empty character vector of column names
  if (!is.character(variables) || length(variables) == 0L ||
      anyNA(variables) || any(!nzchar(variables))) {
    stop("'variables' must be a non-empty character vector of column names.",
         call. = FALSE)
  }

  # Check if all specified variables exist in the data frame
  missing_variables <- setdiff(variables, names(data))

  if (length(missing_variables) > 0L) {
    stop(
      "The following variables were not found in 'data': ",
      paste(missing_variables, collapse = ", "),
      call. = FALSE
    )
  }

  # Check if all specified variables are numeric
  non_numeric_variables <- variables[
    !vapply(data[variables], is.numeric, logical(1))
  ]

  if (length(non_numeric_variables) > 0L) {
    stop(
      "The following variables must be numeric: ",
      paste(non_numeric_variables, collapse = ", "),
      call. = FALSE
    )
  }

  # Check if group is a single character value naming a factor
  # column in the data frame
  if (missing(group) || !is.character(group) || length(group) != 1L ||
      is.na(group) || !nzchar(group)) {
    stop("'group' must name exactly one column.", call. = FALSE)
  }

  if (!group %in% names(data)) {
    stop("The grouping variable '", group, "' was not found in 'data'.",
         call. = FALSE)
  }

  if (!is.factor(data[[group]])) {
    stop("The grouping variable '", group, "' must be a factor.",
         call. = FALSE)
  }

  # Drop unused group levels (levels with no observations) and
  # check that there are at least two observed levels
  data[[group]] <- droplevels(data[[group]])

  if (nlevels(data[[group]]) < 2L) {
    stop("The grouping variable '", group,
         "' must have at least two observed levels.", call. = FALSE)
  }

  if (any(grepl(" vs ", levels(data[[group]]), fixed = TRUE))) {
    stop("Group labels cannot contain ' vs ' (with a space on each side).",
         call. = FALSE)
  }

  # Check if id is a single character value naming a column in the data frame
  # with no missing values and no duplicate rows when paired = TRUE
  if (paired) {
    if (!is.character(id) || length(id) != 1L || is.na(id) || !nzchar(id)) {
      stop("'id' must name exactly one column when 'paired = TRUE'.",
           call. = FALSE)
    }

    if (!id %in% names(data)) {
      stop("The ID variable '", id, "' was not found in 'data'.",
           call. = FALSE)
    }

    subject_ids <- data[[id]]
    if (anyNA(subject_ids) ||
        (is.factor(subject_ids) && anyNA(as.character(subject_ids)))) {
      stop("Subject ID column '", id, "' contains missing values. ",
           "Paired analyses require a subject ID for every row.", call. = FALSE)
    }

    duplicate_row <- anyDuplicated(data[c(id, group)])
    if (duplicate_row > 0L) {
      stop("Duplicate paired observation: subject ID '",
           as.character(subject_ids[duplicate_row]),
           "' has more than one row for group '",
           as.character(data[[group]][duplicate_row]), "'.", call. = FALSE)
    }
  }

  # convert statistic to lower case for consistency
  statistic <- stringr::str_to_lower(statistic)

  # Function to compute summary statistics for each group such as
  # mean, sd, median, iqr, min, max, q1, q3
  compute.stats <- function(data, group, name, levels, statistic, num_dec) {

    stats <- sapply(levels, function(lvl) {

      x <- data %>%
        dplyr::filter(.data[[group]] == lvl) %>%
        dplyr::pull(!!name)

      vals <- list(
        mean   = round(mean(x, na.rm = TRUE), num_dec),
        sd     = round(stats::sd(x, na.rm = TRUE), num_dec),
        median = round(stats::median(x, na.rm = TRUE), num_dec),
        iqr    = round(stats::IQR(x, na.rm = TRUE), num_dec),
        min    = round(min(x, na.rm = TRUE), num_dec),
        max    = round(max(x, na.rm = TRUE), num_dec),
        q1     = round(stats::quantile(x, 0.25, na.rm = TRUE), num_dec),
        q3     = round(stats::quantile(x, 0.75, na.rm = TRUE), num_dec),
        n      = sum(!is.na(x)),
        range  = paste0(
          round(min(x, na.rm = TRUE), num_dec),
          "-",
          round(max(x, na.rm = TRUE), num_dec)
        )
      )
      glue::glue_data(vals, statistic)
    })

    return(stats)
  }

  # Split dichotomous variable
  if (nlevels(data[[group]]) == 2) {

    levels <- levels(data[[group]])
    table.p <- matrix(nrow = length(variables), ncol = 5) %>%
      as.data.frame %>%
      `colnames<-`(c("Variable",
                     paste0(stringr::str_to_sentence(gsub("[{}]", "", statistic)), ": ", levels[1]),
                     paste0(stringr::str_to_sentence(gsub("[{}]", "", statistic)), ": ", levels[2]),
                     "pvalue", "padj")) %>%
      dplyr::mutate(Variable = variables)

    # Paired FALSE: Mann-Whitney Test
    if (paired == FALSE) {

      for (i in seq_along(variables)) {
        name <- variables[i]

        stats <- compute.stats(data = data, group = group, name = name, levels = levels, statistic = statistic, num_dec = num_dec)

        table.p[table.p$Variable == name, 2] <- stats[1]
        table.p[table.p$Variable == name, 3] <- stats[2]
        table.p[table.p$Variable == name, "pvalue"] <- stats::wilcox.test(data[[name]] ~ data[[group]])$p.value

        if (verbose) LandS::Progress_bar(current = which(name == variables),
                                         total = length(variables), start_time = start_time,
                                         bar_fill = "\u2588", bar_void = "\u2591")
      }

      if (verbose) message("Mann-Whitney Rank Sum test used")
    }

    # Paired TRUE: Wilcoxon Test
    if (paired == TRUE) {

      if (sum(is.na(data[, variables])) > 0) {
        warning("IDs with NA will be removed \n Summary statistics are computed on filtered data")
      }

      for (i in seq_along(variables)) {
        name <- variables[i]

        if (sum(is.na(data[[name]])) > 0) {
          vett_excl <- data %>% dplyr::filter(is.na(.data[[name]])) %>% dplyr::pull(.data[[id]])
          data_filtered <- data %>% dplyr::filter(!.data[[id]] %in% vett_excl)
        } else {
          data_filtered <- data
        }

        stats <- compute.stats(data = data_filtered, group = group, name = name, levels = levels, statistic = statistic, num_dec = num_dec)

        paired_data <- data_filtered %>%
          dplyr::select(dplyr::all_of(c(id, group, name))) %>%
          tidyr::pivot_wider(names_from = dplyr::all_of(group),
                             values_from = dplyr::all_of(name))
        group1 <- paired_data[[levels[1]]]
        group2 <- paired_data[[levels[2]]]

        if (anyNA(group1) || anyNA(group2)) {
          stop(
            "Each subject must have one non-missing observation in both group levels.",
            call. = FALSE
          )
        }

        table.p[table.p$Variable == name, 2] <- stats[1]
        table.p[table.p$Variable == name, 3] <- stats[2]
        table.p[table.p$Variable == name, "pvalue"] <- stats::wilcox.test(group1, group2, paired = TRUE)$p.value

        if (verbose) LandS::Progress_bar(current = which(name == variables),
                                         total = length(variables), start_time = start_time,
                                         bar_fill = "\u2588", bar_void = "\u2591")
      }

      if (verbose) message("Wilcoxon signed rank test used")
    }

  } else { # More than 2 groups

    posthoc <- NULL

    # Posthoc test to perform
    if (!is.null(type)) {
      type <- tolower(type)
    }
    levels <- data[[group]] %>% levels()

    matrix_contrasts <- levels %>% utils::combn(2) %>% t()
    vett_contrasts <- paste(matrix_contrasts[, 1], "vs", matrix_contrasts[, 2])

    # Dataframe results
    table.p <- matrix(nrow = length(variables), ncol = 3 + nlevels(data[[group]]) + length(vett_contrasts)) %>%
      as.data.frame %>%
      `colnames<-`(c("Variable",
                     paste0(stringr::str_to_sentence(gsub("[{}]", "", statistic)), ": ", levels(data[[group]])),
                     "Omnibus.raw", "Omnibus.padj", vett_contrasts)) %>%
      dplyr::mutate(Variable = variables)

    # Friedman test and post hoc tests
    if (paired == TRUE) {
      if (is.null(type)) {
        type <- "e"
      }

      if (sum(is.na(data[, variables])) > 0) {
        warning("IDs with NA will be removed \n Summary statistics are computed on filtered data")
      }

      stopifnot(
        "Data matrix must be a complete block design format. Please check function details section" =
          data %>%
          dplyr::group_by(.data[[id]]) %>%
          dplyr::summarise(
            complete = dplyr::n_distinct(.data[[group]]) == length(levels),
            .groups = "drop"
          ) %>%
          dplyr::pull("complete") %>%
          all()
      )

      # Drop unused levels in the ID column
      if (is.factor(data[[id]])) {
        data[[id]] <- droplevels(data[[id]])
      }

      # Compute Friedman test
      # Friedman test is computed on `data` and not on `data_filtered` because the function
      # automatically excludes IDs with NA in the complete-block design
      table.p[["Omnibus.raw"]] <- sapply(variables, FUN = function(x) stats::friedman.test(y = data[[x]], groups = data[[group]], blocks = data[[id]])$p.value)
      table.p[["Omnibus.padj"]] <- stats::p.adjust(table.p[["Omnibus.raw"]], method = p_adjust_method)


      # Compute post-hoc on filtered data
      for (i in seq_along(variables)) {
        name <- variables[i]

        # Filter data: for the current outcome, keep only subjects with complete measurements
        # and drop any unused subject ID levels.
        if (sum(is.na(data[[name]])) > 0) {
          vett_excl <- data %>% dplyr::filter(is.na(.data[[name]])) %>% dplyr::pull(.data[[id]])
          data_filtered <- data %>% dplyr::filter(!.data[[id]] %in% vett_excl)
          # An unused ID level otherwise appears as an empty block.
          if (is.factor(data_filtered[[id]])) {
            data_filtered[[id]] <- droplevels(data_filtered[[id]])
          }
        } else {
          data_filtered <- data
        }

        # Compute per-group summaries for the current outcome using complete subjects.
        # If no subjects remain, leave the summary cells as NA.
        if (nrow(data_filtered) > 0) {
          table.p[table.p$Variable == name, 1+(1:nlevels(data[[group]]))] <-
            compute.stats(data = data_filtered, group = group, name = name, levels = levels, statistic = statistic, num_dec = num_dec)
        } else {

        }

        # Compute post-hoc tests only if the omnibus test is significant. If the omnibus test is not significant, leave the post-hoc cells as NA.
        if(!is.na(table.p[table.p$Variable == name, "Omnibus.padj"]) && table.p[table.p$Variable == name, "Omnibus.padj"] <= omnibus_threshold) {
          # If the omnibus test is significant, perform pairwise comparisons
          if (type == "c" || type == "conover") {
            mat_posthoc <- PMCMRplus::frdAllPairsConoverTest(y = data_filtered[[name]], groups = data_filtered[[group]], blocks = data_filtered[[id]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Conover's All-Pairs Rank Comparison Test"
          } else if(type == "e" || type == "exact") {
            mat_posthoc <- PMCMRplus::frdAllPairsExactTest(y = data_filtered[[name]], groups = data_filtered[[group]], blocks = data_filtered[[id]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Exact All-Pairs Comparisons Test"
          } else if(type == "n" || type == "nemenyi") {
            mat_posthoc <- PMCMRplus::frdAllPairsNemenyiTest(y = data_filtered[[name]], groups = data_filtered[[group]], blocks = data_filtered[[id]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Nemenyi's All-Pairs Rank Comparison Test"
          } else if(type == "m" || type == "miller") {
            mat_posthoc <- PMCMRplus::frdAllPairsMillerTest(y = data_filtered[[name]], groups = data_filtered[[group]], blocks = data_filtered[[id]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Millers's All-Pairs Comparisons Test"
          } else if(type == "w" || type == "wilcoxon") {
            listIDs <- base::split(data_filtered, data_filtered[[group]]) %>% base::lapply(function(x) stats::setNames(x[[name]], x[[id]]))
            stopifnot("IDs are not sorted in the appropriate order within group variable. \n Please refer to function description for details" =
                        all(vapply(listIDs[-1], function(x) identical(names(x), names(listIDs[[1]])), logical(1))))
            mat_posthoc <- stats::pairwise.wilcox.test(data_filtered[[name]], g = data_filtered[[group]], p.adjust.method = p_adjust_method, paired = TRUE)$p.value
            posthoc = "Pairwise Wilcoxon Signed-Rank Tests"
          } else {
            stop("Pairwise comparison is not defined properly \n Please refer to function description for details")
          }

          # Move the post-hoc p-values to the correct cells in the output table
          for (contrast in vett_contrasts) {
            x <- strsplit(contrast, " vs ")[[1]]
            table.p[table.p$Variable == name, contrast] <- mat_posthoc[x[2], x[1]]
          }
        } else {
          # If the omnibus test is not significant, do not perform pairwise comparisons
        }
        if (verbose) LandS::Progress_bar(current = i,
                                         total = length(variables), start_time = start_time,
                                         bar_fill = "\u2588", bar_void = "\u2591")
      }

      if (verbose) {
        if (is.null(posthoc)) {
          message(
            "Friedman rank sum test used; no post-hoc comparisons were ",
            "performed because no adjusted omnibus p-value met the threshold."
          )
        } else {
          message(paste("Friedman rank sum omnibus and", posthoc, "were used"))
        }
      }
    }

    # Paired False: Kruskal Wallis and post hoc tests
    if(paired == FALSE) {
      if (is.null(type)) {
        type <- "d"
      }
      # Kruskal-Wallis test
      table.p[["Omnibus.raw"]] <- sapply(variables, FUN = function(x) stats::kruskal.test(data[[x]], data[[group]])$p.value)
      table.p[["Omnibus.padj"]] <- stats::p.adjust(table.p[["Omnibus.raw"]], method = p_adjust_method)

      for (i in seq_along(variables)) {
        name <- variables[i]

        # Compute per-group summaries for the current outcome.
        table.p[table.p$Variable == name, 1+(1:nlevels(data[[group]]))] <-
          compute.stats(data = data, group = group, name = name, levels = levels, statistic = statistic, num_dec = num_dec)

        # Compute post-hoc tests only if the omnibus test is significant. If the omnibus test is not significant, leave the post-hoc cells as NA.
        if(!is.na(table.p[table.p$Variable == name, "Omnibus.padj"]) && table.p[table.p$Variable == name, "Omnibus.padj"] <= omnibus_threshold) {
          # If the omnibus test is significant, perform pairwise comparisons
          if (type == "c" || type == "conover") {
            mat_posthoc <- PMCMRplus::kwAllPairsConoverTest(x = data[[name]], g = data[[group]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Conover's All-Pairs Rank Comparison Test"
          } else if (type == "d" || type == "dunn") {
            mat_posthoc <- PMCMRplus::kwAllPairsDunnTest(x = data[[name]], g = data[[group]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Dunn's All-Pairs Rank Comparison Test"
          } else if (type == "n" || type == "nemenyi") {
            mat_posthoc <- PMCMRplus::kwAllPairsNemenyiTest(x = data[[name]], g = data[[group]], p.adjust.method = p_adjust_method)$p.value
            posthoc = "Nemenyi's All-Pairs Rank Comparison Test"
          } else if (type == "m" || type == "mann-whitney" || type == "mannwhitney" || type == "wilcoxon" || type == "w") {
            mat_posthoc <- stats::pairwise.wilcox.test(data[[name]], g = data[[group]], p.adjust.method = p_adjust_method, paired = FALSE)$p.value
            posthoc = "Pairwise Wilcoxon Rank Sum Tests"
          } else {
            stop("Pairwise comparison is not defined properly \n Please refer to function description for details")
          }

          # Move the post-hoc p-values to the correct cells in the output table
          for (contrast in vett_contrasts) {
            x <- strsplit(contrast, " vs ")[[1]]
            table.p[table.p$Variable == name, contrast] <- mat_posthoc[x[2], x[1]]
          }

        } else {
          # If the omnibus test is not significant, do not perform pairwise comparisons
        }

        if (verbose) LandS::Progress_bar(current = i,
                                         total = length(variables), start_time = start_time,
                                         bar_fill = "\u2588", bar_void = "\u2591")
      }

      if (verbose) {
        if (is.null(posthoc)) {
          message(
            "Kruskal-Wallis rank sum test used; no post-hoc comparisons were ",
            "performed because no adjusted omnibus p-value met the threshold."
          )
        } else {
          message(paste("Kruskal-Wallis rank sum omnibus and", posthoc, "were used"))
        }
      }
    }
  }

  # Compute the adjusted p-values for the raw test in case of two groups (adjusted omnibus are computed above)
  # and format the p-values for the formatted test
  res[["Raw_tests"]] <- table.p %>%
    dplyr::mutate(dplyr::across(dplyr::any_of("padj"), ~stats::p.adjust(.data[["pvalue"]], p_adjust_method)))

  res[["Form_tests"]] <- res[["Raw_tests"]] %>%
    dplyr::arrange(.data[[if ("Omnibus.padj" %in% names(table.p)) "Omnibus.padj" else "padj"]]) %>%
    dplyr::mutate(dplyr::across((2+length(levels)):dplyr::last_col(), function(x) LandS::formatz_p(x)))

  res[[3]] <- res[["Raw_tests"]] %>%
    dplyr::select(.data[["Variable"]], (2+length(levels)):dplyr::last_col())

  # Rename the third element of the list to indicate the type of test and p-value adjustment method used
  names(res)[3] <- dplyr::case_when(nlevels(data[[group]]) == 2 & paired == FALSE ~ paste("MW", p_adjust_method, sep = "_"),
                                    nlevels(data[[group]]) == 2 & paired == TRUE ~ paste("WS", p_adjust_method, sep = "_"),
                                    nlevels(data[[group]]) > 2 & paired == FALSE ~ paste("KW", type, p_adjust_method, sep = "_"),
                                    nlevels(data[[group]]) > 2 & paired == TRUE ~ paste("FR", type, p_adjust_method, sep = "_"))

  # If the user requested an Excel output, write the results to an Excel file
  if (excel) {
    writexl::write_xlsx(res, path = excel_path)
    return(res)
  }else{
    return(res)
  }
}
