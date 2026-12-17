# R03-C.2: isolated residual amplitude and energy certificate.

.saraOlsResidualEnergyCertificate <- function(fit, retained_design, y, original_id, b,
                                               byte_budget = 32 * 1024^2) {
  work <- .saraOlsResidualWork(fit, retained_design, y, original_id, b, byte_budget)
  if (!identical(work$status, "evaluated"))
    return(work)

  u <- .Machine$double.eps / 2
  down <- 1 - 8 * u
  up <- 1 + 8 * u
  outward_ratio <- .saraOlsR02Upper
  E <- work$error_bound

  # C.1 screens every nonzero entry in [2^-200, 2^200]. The squares
  # and their sum are comfortably normal, so a scaled square is unnecessary.
  squared_norm <- sum(work$center * work$center)
  norm_padding <- 8 * (fit$n + 2) * u
  H_lo <- sqrt(squared_norm * (1 - norm_padding)) * down
  H_hi <- sqrt(squared_norm * (1 + norm_padding)) * up
  lower <- max(0, (H_lo - E) * down)
  upper <- (H_hi + E) * up
  scaled_error <- 32 * E
  amplitude_ratio <- if (H_lo > 0) outward_ratio(scaled_error / H_lo) else Inf
  amplitude_ok <- lower > 0 && is.finite(upper) && scaled_error < H_lo && amplitude_ratio < 1

  rss_interval <- variance_interval <- NULL
  if (amplitude_ok) {
    rss_interval <- c(lower = (lower * lower) * down,
                      upper = (upper * upper) * up)
    # C.1 admits only positive df. Scale the enclosure before choosing
    # a variance center and deciding its representation independently.
    variance_interval <- (rss_interval / fit$df_residual) * c(down, up)
  }

  quantity <- function(interval, ordinary) {
    center <- radius <- NA_real_
    ratio <- Inf
    normal <- !is.null(interval) && all(is.finite(interval)) &&
      interval[["lower"]] > .Machine$double.xmin && interval[["upper"]] < .Machine$double.xmax
    if (normal) {
      lo <- interval[["lower"]]
      hi <- interval[["upper"]]
      center <- lo + (hi - lo) / 2
      # Use the actual rounded midpoint when enclosing its error.
      radius <- max(abs(center - lo), abs(hi - center)) * up
      ratio <- outward_ratio(16 * radius / center)
    }
    certified <- normal && is.finite(ratio) && ratio < 1
    recover <- ordinary$status == "precision_insufficient" && certified
    status <- if (ordinary$status == "ok") "ordinary" else if (recover) "ok" else ordinary$status
    reason <- if (recover) NA_character_ else if (status != "precision_insufficient") ordinary$reason else
      if (!amplitude_ok) "amplitude_uncertified" else if (!normal) "representation_uncertain" else
        "precision_insufficient"
    list(value = if (recover) center else NA_real_, status = status, reason = reason,
         interval = interval, center = center, error_bound = radius,
         decision_ratio = ratio, certified = certified)
  }

  list(status = "evaluated", df_residual = fit$df_residual,
       amplitude = list(work_norm = c(lower = H_lo, upper = H_hi),
                        interval = c(lower = lower, upper = upper),
                        error_bound = E, decision_ratio = amplitude_ratio, certified = amplitude_ok),
       rss = quantity(rss_interval, fit$availability$rss),
       sigma2 = quantity(variance_interval, fit$availability$sigma2),
       residual = .saraOlsResidualRows(fit, work))
}
