#' Estimate AMCEs from conjoint data
#'
#' @description Estimates average marginal component effects (AMCEs) using an
#'   OLS linear probability model, optionally with clustered standard errors.
#'
#' @param data A data.frame containing the conjoint data (one row per profile
#'   in each pairwise comparison).
#' @param formula A formula specifying the model. The left-hand side should be
#'   the binary outcome variable (e.g. `choice`) and the right-hand side should
#'   list the conjoint attributes (e.g. `choice ~ party + age + gender`).
#' @param id Character string. Column name identifying individual respondents,
#'   used for clustering standard errors. If `NULL`, heteroskedasticity-robust
#'   (HC2) standard errors are used instead.
#' @param se_type Character string. Type of standard error. Default is `"CR2"`
#'   (cluster-robust). See [estimatr::lm_robust()] for options.
#'
#' @return A data.frame (tibble-like) of coefficient estimates with columns:
#'   `term`, `estimate`, `std.error`, `statistic`, `p.value`, `conf.low`,
#'   `conf.high`, `attribute`, and `level`.
#'
#' @details Attribute columns are automatically converted to factors. The
#'   `attribute` and `level` columns in the output are parsed from the
#'   coefficient names to facilitate plotting.
#'
#' @examples
#' d <- data.frame(
#'   choice = sample(0:1, 100, replace = TRUE),
#'   party = sample(c("Dem", "Rep", "Ind"), 100, replace = TRUE),
#'   age = sample(c("30", "50", "70"), 100, replace = TRUE),
#'   id = rep(1:10, each = 10)
#' )
#' cj_amce(d, choice ~ party + age, id = "id")
#'
#' @importFrom stats as.formula terms
#' @export
cj_amce <- function(data, formula, id = NULL, se_type = "CR2") {

  # Extract attribute names from formula
  att_names <- all.vars(formula)[-1]

  # Convert character columns to factors
  for (att in att_names) {
    if (is.character(data[[att]])) {
      data[[att]] <- as.factor(data[[att]])
    }
  }

  # Estimate model
  if (!is.null(id)) {
    if (!(id %in% names(data))) {
      stop("Column '", id, "' not found in data")
    }
    # Use a temporary column so estimatr can find it by name
    data$.cjrank_cluster <- data[[id]]
    mod <- estimatr::lm_robust(formula, data = data,
                                clusters = .cjrank_cluster, se_type = se_type)
  } else {
    mod <- estimatr::lm_robust(formula, data = data, se_type = "HC2")
  }

  # Tidy output
  mod_df <- .tidy_amce(mod, att_names)

  return(mod_df)
}


#' Parse AMCE model output into a tidy data.frame
#' @param mod An lm_robust model object.
#' @param att_names Character vector of attribute names used in the model.
#' @return A data.frame with parsed attribute and level columns.
#' @keywords internal
.tidy_amce <- function(mod, att_names) {

  mod_df <- as.data.frame(summary(mod)$coefficients)
  mod_df$term <- rownames(mod_df)
  rownames(mod_df) <- NULL

  names(mod_df)[names(mod_df) == "Estimate"] <- "estimate"
  names(mod_df)[names(mod_df) == "Std. Error"] <- "std.error"
  names(mod_df)[names(mod_df) == "Pr(>|t|)"] <- "p.value"
  names(mod_df)[names(mod_df) == "CI Lower"] <- "conf.low"
  names(mod_df)[names(mod_df) == "CI Upper"] <- "conf.high"
  names(mod_df)[names(mod_df) == "t value"] <- "statistic"

  # Parse attribute and level from term names
  mod_df$attribute <- NA_character_
  mod_df$level <- mod_df$term

  # Sort att_names by length (longest first) to avoid partial matches
  # Also handle backtick-quoted names (e.g., `Career experience`)

  for (att in att_names[order(-nchar(att_names))]) {
    bt_att <- paste0("`", att, "`")
    # Match both bare and backtick-quoted forms
    matches_bare <- startsWith(mod_df$term, att)
    matches_bt <- startsWith(mod_df$term, bt_att)
    matches <- matches_bare | matches_bt

    mod_df$attribute[matches & is.na(mod_df$attribute)] <- att
    mod_df$level[matches_bt] <- sub(paste0("^`", att, "`"), "", mod_df$level[matches_bt])
    mod_df$level[matches_bare & !matches_bt] <- sub(paste0("^", att), "", mod_df$level[matches_bare & !matches_bt])
  }

  mod_df$attribute[mod_df$term == "(Intercept)"] <- "(Intercept)"
  mod_df$level[mod_df$term == "(Intercept)"] <- "(Intercept)"

  return(mod_df)
}
