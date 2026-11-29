# Logistic and modified Poisson models with robust variance.
# MIMIC-IV (one hospital): HC0 sandwich variance with normal reference.
# eICU-CRD: hospital-clustered sandwich variance (HC1 with cluster adjustment) and t(G - 1) reference.

BASE <- c("age10", "male", "map10")
MIN_EVENTS <- 20

fit_one <- function(d, source, cov = BASE, endpoint = "death", term = "x", family = "binomial") {
  fields <- unique(c(endpoint, "site", term, cov))
  s <- d[stats::complete.cases(d[, fields, drop = FALSE]), , drop = FALSE]
  ev <- sum(s[[endpoint]]); G <- length(unique(s$site))
  sparse <- min(ev, nrow(s) - ev) < MIN_EVENTS || (source == "eicu" && G < 10)
  if (sparse) return(list(sparse = TRUE, s = s, source = source, endpoint = endpoint, G = G))
  keep <- setdiff(unique(cov), term)
  keep <- keep[vapply(keep, function(k) length(unique(s[[k]])) > 1, logical(1))]
  f <- stats::reformulate(c(term, keep), response = endpoint)
  fam <- if (family == "poisson") stats::poisson() else stats::binomial()
  m <- stats::glm(f, data = s, family = fam, control = stats::glm.control(epsilon = 1e-12, maxit = 100))
  if (!m$converged || anyNA(stats::coef(m))) stop(sprintf("unstable fit: %s %s", source, term))
  V <- if (source == "eicu") sandwich::vcovCL(m, cluster = s$site, type = "HC1", cadjust = TRUE)
       else sandwich::vcovHC(m, type = "HC0")
  list(sparse = FALSE, m = m, b = stats::coef(m), V = V, G = G, s = s, source = source, endpoint = endpoint)
}

crit_q <- function(fm) if (fm$source == "eicu") stats::qt(0.975, fm$G - 1) else stats::qnorm(0.975)
p_ref <- function(fm, z) if (fm$source == "eicu") 2 * stats::pt(-abs(z), fm$G - 1) else 2 * stats::pnorm(-abs(z))

lincom <- function(fm, w, exp_scale = TRUE) {
  g <- stats::setNames(rep(0, length(fm$b)), names(fm$b)); g[names(w)] <- unlist(w)
  est <- sum(g * fm$b); se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm)
  v <- c(est, est - q * se, est + q * se); if (exp_scale) v <- exp(v)
  c(effect = v[1], low = v[2], high = v[3], p = p_ref(fm, est / se))
}

std_risk <- function(fm, term, value) {
  X <- stats::model.matrix(fm$m); X[, term] <- value
  pr <- stats::plogis(as.vector(X %*% fm$b))
  list(risk = mean(pr), grad = colMeans(X * (pr * (1 - pr))))
}

# Standardized risk difference (percentage points) between two exposure values, delta-method variance.
std_diff <- function(fm, term, hi, lo) {
  r1 <- std_risk(fm, term, hi); r0 <- std_risk(fm, term, lo)
  est <- 100 * (r1$risk - r0$risk); g <- 100 * (r1$grad - r0$grad)
  se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm)
  c(effect = est, low = est - q * se, high = est + q * se, p = p_ref(fm, est / se),
    risk_lo = r0$risk, risk_hi = r1$risk)
}

std_curve <- function(fm, term, grid) {
  do.call(rbind, lapply(grid, function(v) {
    r <- std_risk(fm, term, v); g <- r$grad / (r$risk * (1 - r$risk))
    se <- sqrt(as.numeric(t(g) %*% fm$V %*% g)); q <- crit_q(fm); lg <- stats::qlogis(r$risk)
    data.frame(x = v, risk = r$risk, lo = stats::plogis(lg - q * se), hi = stats::plogis(lg + q * se))
  }))
}

row_of <- function(fm, section, analysis, measure, v = NULL, endpoint = fm$endpoint) {
  base <- data.frame(source = fm$source, section = section, analysis = analysis, endpoint = endpoint,
                     measure = measure, n = nrow(fm$s), events = sum(fm$s[[fm$endpoint]]), sites = fm$G,
                     effect = NA_real_, low = NA_real_, high = NA_real_, p = NA_real_,
                     status = if (fm$sparse) "not estimable" else "estimated", stringsAsFactors = FALSE)
  if (!is.null(v)) { base$effect <- v[["effect"]]; base$low <- v[["low"]]; base$high <- v[["high"]]; base$p <- v[["p"]] }
  base
}

estimate <- function(d, source, section, analysis, cov = BASE, endpoint = "death", term = "x", measure = "OR") {
  fm <- fit_one(d, source, cov, endpoint, term, if (measure == "RR") "poisson" else "binomial")
  if (fm$sparse) return(row_of(fm, section, analysis, measure))
  row_of(fm, section, analysis, measure, lincom(fm, stats::setNames(list(1), term)))
}

e_value <- function(rr) ifelse(rr <= 1, 1, rr + sqrt(rr * (rr - 1)))
