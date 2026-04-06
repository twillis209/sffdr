#' @title Plotting function for fpi0 object
#' @description
#'  Visualise the marginal relationship between each informative variable and
#'  the estimated functional proportion of null hypotheses (fpi0). One panel
#'  is produced per variable, showing a scatter of fpi0 against the
#'  rank-transformed variable together with a loess smooth. If \code{mpi0} is
#'  supplied, the interior knot positions from the natural spline model are
#'  overlaid as vertical lines.
#'
#' @param x An \code{fpi0} object returned by \code{\link{fpi0est}}.
#' @param z A matrix or data frame of rank-transformed covariates, typically
#'   \code{mpi0$zt} from \code{\link{pi0_model}}.
#' @param mpi0 Optional. The list returned by \code{\link{pi0_model}}.
#'   When supplied, interior knot positions are extracted from \code{mpi0$fmod}
#'   and drawn as vertical lines on each panel.
#' @param vars Optional. Character vector of variable names or integer indices
#'   specifying which variables to plot. Defaults to all columns of \code{z}.
#' @param ncol Number of columns in the plot grid. Default is 2.
#' @param alpha Point transparency. Default is 0.3.
#' @param sample_n Maximum number of points to plot per panel (random
#'   subsample for large datasets). Default is 20000.
#' @param \ldots Additional arguments. Currently unused.
#'
#' @return A \code{patchwork} ggplot object.
#'
#' @examples
#' \dontrun{
#' mpi0 <- pi0_model(z)
#' fpi0_out <- fpi0est(p, mpi0)
#' plot(fpi0_out, z = mpi0$zt, mpi0 = mpi0)
#' }
#'
#' @author Andrew J. Bass
#' @seealso \code{\link{fpi0est}}, \code{\link{pi0_model}}
#' @import patchwork ggplot2
#' @export
plot.fpi0 <- function(x, z, mpi0 = NULL, vars = NULL, ncol = 2, alpha = 0.3, sample_n = 20000, ...) {
  fpi0_val <- covariate <- fpi0 <- NULL  # R CMD check

  if (missing(z)) {
    stop("Please supply 'z', e.g. plot(fpi0_out, z = mpi0$zt)")
  }

  z <- as.data.frame(z)
  var_names <- colnames(z)
  fpi0_vec <- x$fpi0

  if (length(fpi0_vec) != nrow(z)) {
    stop(
      "'z' must have the same number of rows as there are fpi0 estimates ",
      sprintf("(%d).", length(fpi0_vec))
    )
  }

  # Validate and resolve vars selection
  if (!is.null(vars)) {
    if (is.numeric(vars)) {
      if (any(vars < 1) || any(vars > length(var_names))) {
        stop(sprintf(
          "'vars' indices out of range. Must be between 1 and %d.",
          length(var_names)
        ))
      }
      vars <- var_names[vars]
    }
    unknown <- setdiff(vars, var_names)
    if (length(unknown) > 0) {
      stop(sprintf(
        "Unknown variable(s) in 'vars': %s",
        paste(unknown, collapse = ", ")
      ))
    }
    z <- z[, vars, drop = FALSE]
    var_names <- vars
  }

  # Extract interior knots from mpi0$fmod if provided
  knots_by_var <- if (!is.null(mpi0)) {
    extract_ns_knots(mpi0$fmod)
  } else {
    list()
  }

  keep <- !is.na(fpi0_vec) & !apply(z, 1, anyNA)
  z_clean <- z[keep, , drop = FALSE]
  fpi0_clean <- fpi0_vec[keep]

  # Subsample for plotting efficiency
  n <- nrow(z_clean)
  if (n > sample_n) {
    idx <- sample.int(n, sample_n)
    z_clean <- z_clean[idx, , drop = FALSE]
    fpi0_clean <- fpi0_clean[idx]
  }

  plots <- lapply(var_names, function(vn) {
    df <- data.frame(covariate = z_clean[[vn]], fpi0 = fpi0_clean)
    p <- ggplot(df, aes(x = covariate, y = fpi0)) +
      geom_point(size = 0.4, alpha = alpha, colour = "steelblue") +
      geom_smooth(
        method = "loess", formula = y ~ x,
        colour = "firebrick", se = TRUE, linewidth = 0.8
      ) +
      scale_y_continuous(limits = c(0, 1)) +
      labs(
        x = vn,
        y = expression(hat(pi)[0](z))
      ) +
      theme_bw()

    knots <- knots_by_var[[vn]]
    if (length(knots) > 0) {
      p <- p + geom_vline(
        xintercept = knots,
        linetype = "dashed",
        colour = "grey40",
        linewidth = 0.5
      )
    }
    p
  })

  patchwork::wrap_plots(plots, ncol = ncol) +
    patchwork::plot_annotation(
      ## title = expression("Marginal fit: " * hat(pi)[0] * " vs informative variables"),
      tag_levels = "a", tag_prefix = "(", tag_suffix = ")"
    )
}


#' Extract interior knots from a natural spline formula
#'
#' Parses a formula produced by \code{\link{pi0_model}} and returns a named
#' list of interior knot positions for each \code{splines::ns()} term.
#'
#' @param fmod A formula containing \code{splines::ns()} terms.
#' @return Named list: one element per variable, each a numeric vector of
#'   interior knot positions (may be \code{numeric(0)} if none).
#' @keywords internal
extract_ns_knots <- function(fmod) {
  term_labels <- attr(terms(fmod), "term.labels")
  result <- list()
  for (term in term_labels) {
    call_obj <- parse(text = term)[[1]]
    var_name <- as.character(call_obj[[2]])
    call_args <- as.list(call_obj)[-1]
    knots <- if ("knots" %in% names(call_args)) {
      eval(call_args[["knots"]])
    } else {
      numeric(0)
    }
    result[[var_name]] <- knots
  }
  result
}


#' @title Plotting function for sffdr object
#' @description
#'  Graphical display of the sffdr object
#'
#' @param x A sffdr object.
#' @param rng Significance region to show. Optional.
#' @param \ldots Additional arguments. Currently unused.
#'
#' @return
#' Nothing of interest.
#'
#' @examples
#' # import data
#' data(bmi)
#'
#' # Separate main p-values and conditioning p-values
#' p <- sumstats$bmi
#' z <- as.matrix(sumstats[, -1])
#'
#' # Apply pi0_model to create model
#' fmod <- pi0_model(z)
#'
#' # Estimate functional pi0
#' fpi0_out <- fpi0est(p, z = fmod$zt, pi0_model = fmod$fmod)
#' fpi0 <- fpi0_out$fpi0
#'
#' # Apply sffdr
#' sffdr_out <- sffdr(p, fpi0)
#'
#' # Plot significance results
#' plot(sffdr_out, rng = c(0, 5e-4))
#'
#' @author Andrew J. Bass
#' @seealso \code{\link{sffdr}}
#' @keywords plot
#' @aliases plot, plot.sffdr
#' @import patchwork ggplot2
#' @export
plot.sffdr <- function(x, rng = c(0, 5e-8), ...) {
  z <- pvalue <- fpvalue <- threshold <- sig <- fqvalue <- NULL
  rm_na <- !is.na(x$pvalues)
  pvalues <- x$pvalues[rm_na]
  qvalues <- x$fqvalues[rm_na]
  fpvalues <- x$fpvalues[rm_na]

  fp.ord <- fpvalues[order(fpvalues)]
  if (min(fp.ord) > rng[2]) {
    rng <- c(min(fp.ord), quantile(fp.ord, 1e-2))
  }

  p.ord <- pvalues[fp.ord]

  pi0 <- x$fpi0

  pi0.df <- data.frame(
    z = rank(pi0, ties.method = "random")[which(
      fpvalues >= rng[1] & fpvalues <= rng[2]
    )] /
      length(pi0),
    pi0 = pi0[which(fpvalues >= rng[1] & fpvalues <= rng[2])]
  )

  # surrogate versus pi0
  p1 <- ggplot(pi0.df, aes(x = z, y = pi0)) +
    #geom_point() +
    geom_line() +
    theme_bw() +
    scale_x_log10() +
    xlab("surrogate variable") +
    ylab("prior probability of null") +
    scale_color_brewer(palette = "Set1")

  # functional p versus raw p
  p2 <- ggplot(
    data.frame(
      pvalue = pvalues[which(fpvalues >= rng[1] & fpvalues <= rng[2])],
      fpvalue = fpvalues[which(fpvalues >= rng[1] & fpvalues <= rng[2])]
    ),
    aes(x = pvalue, y = fpvalue)
  ) +
    ylab("functional p-value") +
    scale_x_log10() +
    scale_y_log10() +
    xlab("p-value") +
    geom_point() +
    theme_bw()

  # Functional p versus discoveries
  df1 <- data.frame(
    threshold = fp.ord[fp.ord >= rng[1] & fp.ord <= rng[2]],
    sig = (1 + sum(fp.ord < rng[1])):sum(fp.ord <= rng[2])
  )
  df2 <- data.frame(
    threshold = sort(pvalues[pvalues >= rng[1] & pvalues <= rng[2]]),
    sig = (1 + sum(pvalues < rng[1])):sum(pvalues <= rng[2])
  )
  if (max(df2$threshold) > max(df1$threshold)) {
    df1 <- rbind(
      df1,
      data.frame(threshold = max(df2$threshold), sig = max(df1$sig))
    )
  } else {
    df2 <- rbind(
      df2,
      data.frame(threshold = max(df1$threshold), sig = max(df2$sig))
    )
  }
  if (min(df2$threshold) < min(df1$threshold)) {
    df1 <- rbind(
      df1,
      data.frame(threshold = min(df2$threshold), sig = min(df1$sig))
    )
  } else {
    df2 <- rbind(
      df2,
      data.frame(threshold = min(df1$threshold), sig = min(df2$sig))
    )
  }

  p3 <- ggplot(df1, aes(x = threshold, y = sig, linetype = "Functional P")) +
    xlab("threshold") +
    ylab("significant tests") +
    geom_line() +
    geom_line(data = df2, aes(x = threshold, y = sig, linetype = "Raw P")) +
    theme_bw() +
    scale_linetype_manual("", values = c("solid", "dashed")) +
    theme(
      strip.text.x = element_blank(),
      strip.background = element_rect(fill = NA),
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.position = c(.25, .9),
      legend.text = element_text(size = 7)
    )

  # functional p versus q
  p4 <- ggplot(
    data.frame(
      fpvalue = fpvalues[which(fpvalues >= rng[1] & fpvalues <= rng[2])],
      fqvalue = qvalues[which(fpvalues >= rng[1] & fpvalues <= rng[2])]
    ),
    aes(x = fpvalue, y = fqvalue)
  ) +
    xlab("functional p-value") +
    scale_x_log10() +
    scale_y_log10() +
    ylab("functional q-value") + #geom_point() +
    theme_bw() +
    geom_line() +
    theme_bw() +
    scale_x_log10()

  (p1 + p2) /
    (p3 + p4) +
    plot_annotation(tag_levels = 'a', tag_prefix = "(", tag_suffix = ")")
}
