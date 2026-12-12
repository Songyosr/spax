# SPAX-029: private static Huff / aggregate-CLM allocation map ---------------
#
# The no-state member of the AE ladder (DEC-012): attractiveness is exogenous,
# allocation is one Huff pass (optionally with an outside option), and the
# fixed-point map is constant (dT/dstate = 0), so the equilibrium is reached in
# a single pass. Default allocation is the CLM share itself. The explicit
# `huff_decay` form retains the historical Huff-then-attenuate kernel, which
# equals one HAAE allocation pass at the same attractiveness (SPAX-033).

#' Exogenous Huff attractiveness a_j = (kappa * S_j)^beta
#'
#' Classic Huff uses `beta = 1` (attractiveness proportional to supply). A
#' global scale on `a` cancels when `v0 = 0`. With a positive outside option,
#' scaling attractiveness changes the inside/outside balance unless `v0` is
#' scaled by the same factor.
#' @noRd
.huff_attractiveness <- function(supply, kappa = 1, beta = 1) {
  .chck_numeric_vector(supply, "supply")
  .chck_positive_scalar(kappa, "kappa")
  .chck_positive_scalar(beta, "beta")
  supply <- .coerce_numeric_vector(supply)
  a <- (as.numeric(kappa) * supply)^as.numeric(beta)
  a[!is.finite(a)] <- 0
  a
}

# Preserve the usual reciprocal multiplication (including zero rows) for
# reproducible fits. Only rows whose sum or reciprocal overflows need division.
.clm_shares <- function(weights, v0 = 0) {
  denom <- rowSums(weights) + v0
  factor <- ifelse(denom > 0, 1 / denom, 0)
  extreme <- which(!is.finite(denom) | !is.finite(factor))
  if (length(extreme)) factor[extreme] <- 0
  inside <- .scale(weights, factor, margin = "rows")
  outside <- if (v0 > 0) v0 * factor else rep(0, length(denom))

  if (length(extreme)) {
    # Divide tiny rows by their sum and overflowing rows by the largest
    # finite double. Use the same scale for all choices, including outside.
    divisor <- pmin(denom[extreme], .Machine$double.xmax)
    scaled <- weights[extreme, , drop = FALSE] / divisor
    scaled_outside <- v0 / divisor
    total <- rowSums(scaled) + scaled_outside
    if (any(!is.finite(total))) .stop("CLM choice weights must be finite")
    inside[extreme, ] <- scaled / total
    outside[extreme] <- scaled_outside / total
  }
  list(inside = inside, outside = outside)
}

#' Evaluate the static Huff allocation and derived outputs at exogenous a
#'
#' `v0` is the optional outside-option mass in the choice denominator
#' (`v0 = 0` is pure Huff; `v0 > 0` is the aggregate conditional-logit form
#' with an outside option). `allocation = "clm"` returns the normalized share;
#' `"huff_decay"` multiplies that share by the decay kernel once more, retaining
#' the historical allocation. In both forms `outside_share` describes the
#' explicit choice outside option, not any additional decay attenuation.
#' A zero denominator (no opportunity and no outside option) yields zero
#' inside and outside shares. The returned `target` is the exogenous
#' attractiveness, so the map `T(x) = a` is state-independent.
#' @noRd
.huff_state <- function(a, plan, v0 = 0,
                        allocation = c("clm", "huff_decay")) {
  allocation <- match.arg(allocation)
  .chck_numeric_vector(a, "a")
  .chck_nonnegative_scalar(v0, "v0")
  a <- .coerce_numeric_vector(a)
  if (length(a) != ncol(plan$Kd_active)) {
    .stop("`a` must have one element per facility")
  }
  v0 <- as.numeric(v0)

  opportunity <- .scale(plan$Kd_active, a, margin = "cols")
  shares <- .clm_shares(opportunity, v0)
  huff_share <- shares$inside
  allocation <- if (allocation == "clm") huff_share else huff_share * plan$Kd_active
  access <- rowSums(allocation)
  utilization <- .contract(plan$D_active, allocation, over = "rows")

  list(
    target = a,
    utilization = utilization,
    attractiveness = a,
    access = access,
    allocation = allocation,
    huff_share = huff_share,
    opportunity = opportunity,
    outside_share = shares$outside
  )
}

#' Lean variant of `.huff_state()` for the corrected CLM form (SPAX-061)
#'
#' The same arithmetic in the same order as `.huff_state(allocation = "clm")`, so
#' every returned vector is bit-identical, but only the vectors (target,
#' utilization, attractiveness, access, outside_share) and the requested count
#' matrices are returned: no allocation, share or opportunity matrix outlives
#' the call. `keep` names the count outputs to keep (`"flow"`, `"flow_outside"`),
#' computed with the expressions of the bind's `outputs_requested`.
#' @param demand Active demand, for the count outputs.
#' @noRd
.huff_state_lean <- function(a, plan, v0 = 0, keep = character(), demand = NULL) {
  .lean_counts(.huff_state(a, plan, v0), keep, demand)
}

# Release the full state's matrices before computing any requested counts.
.lean_counts <- function(out, keep, demand) {
  allocation <- out$allocation
  out[c("opportunity", "huff_share", "allocation")] <- NULL
  if (any(c("flow", "flow_outside") %in% keep)) {
    flow <- .clm_flow(allocation, demand)
    if ("flow_outside" %in% keep) {
      out$flow_outside <- .clm_flow_outside(flow, demand * out$outside_share)
    }
    if ("flow" %in% keep) out$flow <- flow
  }
  out
}

#' Evaluate the grouped static CLM at exogenous a
#'
#' Per group g the inside choice probability `P_g` has its own kernel and outside
#' weight `v0[g]`; the pooled allocation is the demand-weighted `P_bar = sum_g
#' D_g P_g / D` with `D` the total demand, so the pooled outputs are the ungrouped
#' ones on the total demand: `utilization = sum_g U_g = crossprod(P_bar, D)`,
#' `access = rowSums(P_bar)` and `outside_share` the demand-weighted outside
#' probability (`access + outside_share = 1`). The by-group outputs
#' `utilization_by_group` (facility by group), `access_by_group` and
#' `outside_share_by_group` (origin by group) are returned too; the group
#' probability matrices are not kept.
#' @param a Attractiveness, one value per facility.
#' @param kernels A list with the weight matrix (origin by facility) of every
#'   group, in the order of the columns of `D_groups`.
#' @param D_groups Demand by origin (rows) and group (columns), nonnegative with
#'   a positive total on every row.
#' @param v0 Outside-option weight of each group.
#' @noRd
.clm_group_state <- function(a, kernels, D_groups, v0) {
  groups <- colnames(D_groups)
  G <- ncol(D_groups)
  if (length(kernels) != G || length(v0) != G) {
    .stop("`kernels` and `v0` must have one element per group")
  }
  K1 <- kernels[[1L]]
  if (length(a) != ncol(K1) || nrow(D_groups) != nrow(K1)) {
    .stop("`a` and `D_groups` must match the weights by facility and origin")
  }
  v0 <- as.numeric(v0)
  if (anyNA(v0) || any(v0 < 0)) .stop("`v0` must be nonnegative")
  weight <- .clm_shares(D_groups)$inside
  pooled <- matrix(0, nrow(K1), ncol(K1), dimnames = dimnames(K1))
  utilization_g <- matrix(0, ncol(K1), G, dimnames = list(colnames(K1), groups))
  access_g <- outside_g <- matrix(0, nrow(K1), G, dimnames = list(rownames(K1), groups))
  for (g in seq_len(G)) {
    shares <- .clm_shares(.scale(kernels[[g]], a, margin = "cols"), v0[g])
    P <- shares$inside
    pooled <- pooled + .scale(P, weight[, g], margin = "rows")
    utilization_g[, g] <- .contract(D_groups[, g], P, over = "rows")
    access_g[, g] <- rowSums(P)
    outside_g[, g] <- shares$outside
  }
  access <- rowSums(pooled)
  outside_share <- if (any(v0 > 0)) rowSums(outside_g * weight) else rep(0, nrow(K1))
  list(
    target = a,
    utilization = unname(rowSums(utilization_g)),
    attractiveness = a,
    access = access,
    allocation = pooled,
    huff_share = pooled,
    outside_share = outside_share,
    utilization_by_group = utilization_g,
    access_by_group = access_g,
    outside_share_by_group = outside_g
  )
}

#' Lean variant of `.clm_group_state()` (SPAX-061)
#'
#' The same arithmetic in the same order, returning the vectors, the by-group
#' outputs (origin or facility by group) and the requested count matrices, but
#' no pooled allocation matrix. See `.huff_state_lean()`.
#' @noRd
.clm_group_state_lean <- function(a, kernels, D_groups, v0, keep = character(),
                                  demand = NULL) {
  .lean_counts(.clm_group_state(a, kernels, D_groups, v0), keep, demand)
}
