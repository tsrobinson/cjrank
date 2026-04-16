#' Bootstrapped attribute importance scores
#'
#' @description Computes attribute importance as the mean absolute AMCE across
#'   levels within each attribute, expressed as a percentage of the total. Uses
#'   bootstrap resampling to estimate uncertainty.
#'
#' @param data A data.frame of conjoint data (after pairwise expansion for
#'   ranked data).
#' @param formula A formula for the AMCE model (see [cj_amce()]).
#' @param id Character string. Column name identifying respondents (used for
#'   clustering in each bootstrap iteration).
#' @param B Integer. Number of bootstrap iterations (default 1000).
#' @param seed Integer. Random seed for reproducibility (default 89).
#' @param ... Additional arguments passed to [cj_amce()].
#'
#' @return A data.frame with columns `attribute`, `importance` (mean percentage
#'   across bootstrap iterations), and `std.error` (bootstrap standard error).
#'
#' @examples
#' \dontrun{
#' cj_boot_importance(conjoint_data, choice ~ party + age + gender, id = "id")
#' }
#'
#' @export
cj_boot_importance <- function(data, formula, id = NULL,
                                B = 1000, seed = 89, ...) {

  set.seed(seed)

  out <- lapply(1:B, function(b) {
    b_idx <- sample(1:nrow(data), nrow(data), replace = TRUE)
    mod_df <- tryCatch(
      cj_amce(data[b_idx, ], formula, id = id, ...),
      error = function(e) NULL
    )

    if (is.null(mod_df)) return(NULL)

    mod_df <- mod_df[mod_df$term != "(Intercept)", ]
    if (nrow(mod_df) == 0) return(NULL)

    # Use tapply for predictable numeric return type
    importance <- tapply(
      abs(as.numeric(mod_df$estimate)),
      mod_df$attribute,
      mean, na.rm = TRUE
    )

    imp_frac <- 100 * importance / sum(importance, na.rm = TRUE)

    data.frame(
      attribute = names(imp_frac),
      imp_frac = as.numeric(imp_frac),
      stringsAsFactors = FALSE
    )
  })

  # Remove NULL iterations (failed bootstrap samples)
  out <- out[!vapply(out, is.null, logical(1))]

  if (length(out) == 0) {
    stop("All bootstrap iterations failed. Check your data and formula.")
  }

  combined <- do.call("rbind", out)

  # Compute mean and SE per attribute
  result <- tapply(combined$imp_frac, combined$attribute, function(x) {
    c(mean = mean(x, na.rm = TRUE), se = stats::sd(x, na.rm = TRUE))
  })

  final <- data.frame(
    attribute = names(result),
    importance = vapply(result, `[`, numeric(1), "mean"),
    std.error = vapply(result, `[`, numeric(1), "se"),
    row.names = NULL,
    stringsAsFactors = FALSE
  )

  return(final)
}
