# Internal C9 transfer contract for F5.
# Covariance selection must not alter the OLS fit
# or replace classical residual variance.

.saraRegressionInferenceBundle <- function(
    fit,
    method = "HC3",
    byte_budget = 128 * 1024^2) {

  fail <- function(code,resources=NULL) {

    list(
      status="unavailable",
      code=code,
      resources=resources
    )
  }

  if (!is.character(method) ||
      length(method)!=1L ||
      is.na(method) ||
      !method %in% paste0("HC",0:4)) {

    return(fail("invalid_method"))
  }

  if (!is.numeric(byte_budget) ||
      length(byte_budget)!=1L ||
      !is.finite(byte_budget) ||
      byte_budget<0) {

    return(fail("invalid_resource_budget"))
  }

  if (missing(fit) ||
      !is.list(fit) ||
      !is.character(fit$status) ||
      length(fit$status)!=1L ||
      is.na(fit$status)) {

    return(fail("invalid_fit"))
  }

  if (!fit$status %in%
      c("ok","empty_sample","numerical_failure") ||
      !is.character(fit$code) ||
      length(fit$code)!=1L ||
      is.na(fit$code)) {

    return(fail("invalid_fit"))
  }

  if (!identical(fit$status,"ok")) {

    return(list(
      status="unavailable",
      code="fit_unavailable",
      fit_status=fit$status,
      fit_code=fit$code
    ))
  }

  valid_count <- function(x) {

    is.numeric(x) &&
      length(x)==1L &&
      is.finite(x) &&
      x>=0 &&
      x==floor(x)
  }

  if (!valid_count(fit$n) ||
      !valid_count(fit$p) ||
      !valid_count(fit$rank) ||
      !valid_count(fit$df_residual) ||
      fit$rank>min(fit$n,fit$p) ||
      fit$df_residual!=fit$n-fit$rank ||
      length(fit$original_id)!=fit$n ||
      !.saraRegressionIds(fit$original_id) ||
      !.saraOlsVector(fit$y,fit$n)) {

    return(fail("invalid_fit"))
  }

  # D125: disjoint provisional reservations.
  # No provider may consume the other's allocation.

  reserve <- 65536

  resources <- list(
    policy="disjoint_provider_reservations",
    byte_budget=byte_budget,
    bundle_workspace=reserve,
    classical_budget=0,
    robust_budget=0,
    reserved_bytes=0
  )

  if (byte_budget<reserve) {

    return(fail(
      "resource_limit",
      resources
    ))
  }

  remaining <- floor(
    byte_budget-reserve
  )

  classical_budget <- floor(
    remaining/2
  )

  robust_budget <- remaining-
    classical_budget

  resources$classical_budget <-
    classical_budget

  resources$robust_budget <-
    robust_budget

  resources$reserved_bytes <-
    reserve+classical_budget+
    robust_budget

  # The classical inference context also provides
  # the common point-estimation interface.

  classical <- .saraInferenceContext(
    fit,
    byte_budget=classical_budget
  )

  robust <- .saraRegressionRobustCovariance(
    fit,
    method=method,
    reduced="none",
    byte_budget=robust_budget
  )

  # D75: structural invalidity is not ordinary
  # provider unavailability. Keep provider-specific
  # numerical and resource limitations independent.
  structural_invalid <- function(context) {

    identical(context$code,"invalid_fit")
  }

  if (structural_invalid(classical) ||
      structural_invalid(robust)) {

    return(fail("invalid_fit",resources))
  }

  classical_ok <- identical(
    classical$status,"ok"
  )

  robust_ok <- identical(
    robust$status,"ok"
  )

  # Preserve provider-specific status and reason.
  # A context can be valid while particular
  # covariance magnitudes remain unavailable.

  sigma2_available <-
    classical_ok &&
    isTRUE(classical$sigma2$available)

  classical_available <-
    sigma2_available &&
    is.null(classical$geometry$reason)

  robust_available <-
    robust_ok &&
    isTRUE(robust$availability$available)

  provider_reason <- function(
      context,available,reason=NULL) {

    if (available)
      return(NA_character_)

    if (!is.null(reason) &&
        length(reason)==1L &&
        !is.na(reason)) {

      return(as.character(reason))
    }

    if (!is.null(context$code) &&
        length(context$code)==1L &&
        !is.na(context$code) &&
        !identical(context$code,"ok")) {

      return(as.character(context$code))
    }

    "provider_unavailable"
  }

  sigma2 <- if (classical_ok)
    classical$sigma2
  else
    NULL

  list(
    schema=1L,
    status="ok",
    fit_validation=if (classical_ok || robust_ok)
      "provider_validated"
    else
      "not_established",
    code="ok",
    method=method,

    fit=fit,

    identity=list(
      original_id=fit$original_id,
      n=fit$n,
      p=fit$p,
      rank=fit$rank,
      df_residual=fit$df_residual
    ),

    df_residual=fit$df_residual,

    residual_variance=list(
      provider="classical",
      magnitude=sigma2,
      available=sigma2_available,
      reason=provider_reason(
        classical,
        sigma2_available,
        classical$sigma2$reason
      )
    ),

    classical=classical,
    robust=robust,

    availability=list(
      point=list(
        available=classical_ok,
        reason=provider_reason(
          classical,classical_ok
        )
      ),
      classical=list(
        context_available=classical_ok,
        available=classical_available,
        reason=provider_reason(
          classical,
          classical_available,
          if (!is.null(classical$geometry$reason))
            classical$geometry$reason
          else
            classical$sigma2$reason
        )
      ),
      robust=list(
        context_available=robust_ok,
        available=robust_available,
        reason=provider_reason(
          robust,
          robust_available,
          robust$availability$reason
        )
      )
    ),

    prediction_policy=list(
      mean_response=list(
        classical=TRUE,
        robust=TRUE
      ),
      individual=list(
        classical=TRUE,
        robust=FALSE
      ),
      residual_variance_provider="classical",
      implementation="deferred_to_F5"
    ),

    resources=resources
  )
}


# Point estimates do not depend on HC selection.

.saraInferenceBundlePoint <- function(
    bundle,contrast,null=0) {

  if (!is.list(bundle) ||
      !identical(bundle$status,"ok") ||
      !isTRUE(
        bundle$availability$point$available
      )) {

    return(list(
      status="unavailable",
      code="point_provider_unavailable"
    ))
  }

  if (missing(contrast) ||
      !.saraOlsVector(contrast,bundle$fit$p) ||
      !.saraOlsVector(null,1L)) {

    return(list(
      status="unavailable",
      code="invalid_point_query"
    ))
  }

  .saraInferencePoint(
    bundle$classical,
    contrast,
    null
  )
}


# Covariance query dispatch.
# No fallback from one covariance method to another.

.saraInferenceBundleCovariance <- function(
    bundle,
    contrast,
    other=NULL,
    provider="classical") {

  if (!is.character(provider) ||
      length(provider)!=1L ||
      is.na(provider) ||
      !provider %in% c(
        "classical","robust"
      )) {

    return(list(
      status="unavailable",
      code="invalid_provider"
    ))
  }

  if (!is.list(bundle) ||
      !identical(bundle$status,"ok") ||
      !isTRUE(
        bundle$availability[[provider]]$
          context_available
      )) {

    return(list(
      status="unavailable",
      code="covariance_provider_unavailable"
    ))
  }

  if (identical(provider,"classical")) {

    return(.saraCovarianceFunctional(
      bundle$classical,
      contrast,
      other
    ))
  }

  .saraRobustCovarianceFunctional(
    bundle$robust,
    contrast,
    other
  )
}
