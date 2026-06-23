# ------------------------------------------------------------------------------
#  llmimpute - Offline Statistical & ML Imputation Engine
#  Zero external dependencies. Pure base R + stats + methods.
# ------------------------------------------------------------------------------

#' @keywords internal
NULL

#' @keywords internal
.lmi_empty_result_offline <- function(data) {
  structure(
    list(data = data, imputations = .empty_imputations(),
         suspicious = NULL, summary = list(n_missing = 0L, n_imputed = 0L),
         call = NULL),
    class = "lmi_result"
  )
}

#' Impute missing values using built-in statistical and ML methods (no API required)
#'
#' @description
#' Fully offline imputation using 20 methods from scratch in base R.
#' No API key, no internet, no third-party packages needed.
#'
#' @param data A `data.frame` or tibble.
#' @param method One of: `"auto"`, `"mean"`, `"median"`, `"mode"`, `"locf"`,
#'   `"nocb"`, `"hotdeck"`, `"pmm"`, `"knn"`, `"linear"`, `"lasso"`,
#'   `"ridge"`, `"bayesian_ridge"`, `"svr"`, `"decision_tree"`,
#'   `"random_forest"`, `"gradient_boost"`, `"missforest"`,
#'   `"pca_impute"`, `"softimpute"`.
#' @param cols Column names to impute. `NULL` = all missing columns.
#' @param na_strings Extra strings treated as `NA`.
#' @param knn_k Neighbours for knn. Default `5L`.
#' @param n_trees Trees for rf/gb/missforest. Default `50L`.
#' @param max_depth Tree depth. Default `4L`.
#' @param shrinkage Learning rate for gradient_boost. Default `0.1`.
#' @param n_iter Iterations for iterative methods. Default `10L`.
#' @param lambda Regularisation for ridge/lasso/bayesian_ridge. Default `1.0`.
#' @param rank SVD rank for pca_impute/softimpute. Default `3L`.
#' @param seed Random seed. Default `42L`.
#' @param verbose Print progress. Default `TRUE`.
#'
#' @return An object of class `lmi_result`.
#'
#' @examples
#' df <- data.frame(
#'   age    = c(25, NA, 35, 40, NA),
#'   income = c(50000, 60000, NA, 80000, 55000),
#'   edu    = c("BSc", NA, "MSc", "BSc", "PhD"),
#'   stringsAsFactors = FALSE
#' )
#' lmi_impute_offline(df)
#' lmi_impute_offline(df, method = "random_forest")
#' lmi_impute_offline(df, method = "softimpute")
#'
#' @seealso \code{\link{lmi_impute}}, \code{\link{lmi_methods}}
#' @export
lmi_impute_offline <- function(
    data,
    method     = c("auto","mean","median","mode","locf","nocb","hotdeck","pmm",
                   "knn","linear","lasso","ridge","bayesian_ridge","svr",
                   "decision_tree","random_forest","gradient_boost",
                   "missforest","pca_impute","softimpute"),
    cols       = NULL,
    na_strings = NULL,
    knn_k      = 5L,
    n_trees    = 50L,
    max_depth  = 4L,
    shrinkage  = 0.1,
    n_iter     = 10L,
    lambda     = 1.0,
    rank       = 3L,
    seed       = 42L,
    verbose    = TRUE
) {
  call   <- match.call()
  method <- match.arg(method)
  if (!is.data.frame(data)) cli::cli_abort("{.arg data} must be a data.frame.")
  if (nrow(data) == 0L)     cli::cli_abort("{.arg data} has zero rows.")

  set.seed(seed)
  data_work   <- .lmi_normalise_na(data, na_strings)
  target_cols <- cols %||% names(data_work)
  miss_info   <- .lmi_find_missing(data_work, target_cols)

  if (is.null(miss_info) || nrow(miss_info) == 0L) {
    if (verbose) cli::cli_inform("No missing values found. Returning data unchanged.")
    return(.lmi_empty_result_offline(data_work))
  }

  if (verbose)
    cli::cli_inform(paste0("Offline [", method, "]: ", nrow(miss_info),
                      " missing cell(s) across ", length(unique(miss_info$col)), " col(s)."))

  ctrl <- list(knn_k=knn_k, n_trees=n_trees, max_depth=max_depth,
               shrinkage=shrinkage, n_iter=n_iter, lambda=lambda)

  # Matrix-level methods
  if (method %in% c("missforest","pca_impute","softimpute")) {
    data_work <- .imp_matrix_method(data_work, method, target_cols, miss_info,
                                    n_trees, max_depth, n_iter, rank, verbose)
    imp_df <- .build_imp_df(miss_info, data_work, method)
    return(.build_result(data_work, data, imp_df, miss_info, method, call))
  }

  # Column-by-column methods
  imputations <- vector("list", length(target_cols))
  for (i in seq_along(target_cols)) {
    col      <- target_cols[i]
    miss_idx <- miss_info$row[miss_info$col == col]
    if (!length(miss_idx)) next
    col_method <- if (method == "auto") .lmi_select_method(data_work, col) else method
    if (verbose) cli::cli_inform(paste0("  ", col, ": ", length(miss_idx), " missing -> ", col_method))
    col_imps <- .lmi_impute_column(data_work, col, miss_idx, col_method, ctrl)
    imputations[[i]] <- col_imps
    orig_class <- class(data_work[[col]])[1L]
    coerced <- tryCatch(switch(orig_class,
      numeric = as.numeric(col_imps$imputed),
      integer = as.integer(col_imps$imputed),
      logical = as.logical(col_imps$imputed),
      col_imps$imputed), error = function(e) col_imps$imputed)
    data_work[[col]][miss_idx] <- coerced
  }

  imp_df <- do.call(rbind, Filter(Negate(is.null), imputations))
  .build_result(data_work, data, imp_df, miss_info, method, call)
}

#' List all available offline imputation methods
#'
#' @description
#' Prints all 20 methods grouped by category with usage guidance.
#'
#' @return Invisibly returns a data.frame of method metadata.
#' @examples
#' lmi_methods()
#' @export
lmi_methods <- function() {
  d <- data.frame(
    method   = c("mean","median","mode","locf","nocb","hotdeck","pmm",
                 "knn","linear","lasso","ridge","bayesian_ridge","svr",
                 "decision_tree","random_forest","gradient_boost",
                 "missforest","pca_impute","softimpute","auto"),
    category = c(rep("Classical",7), rep("ML/Regression",6),
                 rep("Tree/Ensemble",4), rep("Matrix",2), "Meta"),
    best_for = c(
      "Normal numeric, quick baseline",
      "Skewed numeric, outlier-robust",
      "Categorical/factor columns",
      "Ordered/time-series (forward fill)",
      "Ordered/time-series (backward fill)",
      "Non-parametric random draw, any type",
      "Numeric with correlated predictors (OLS-matched)",
      "Numeric, moderate missingness, multiple predictors",
      "Numeric, low missingness, linear relationships",
      "Numeric, many predictors, sparse signal (L1)",
      "Numeric, collinear predictors (L2)",
      "Numeric, small samples, uncertainty-aware",
      "Numeric, non-linear relationships, small data",
      "Any type, single interpretable tree",
      "Any type, ensemble, robust - recommended for production",
      "Numeric, complex non-linear patterns",
      "Mixed types, MAR/MCAR, iterative convergence",
      "Numeric, low-rank structure (collaborative filtering style)",
      "Numeric, matrix completion, high missingness",
      "Auto-selects best method per column"
    ),
    stringsAsFactors = FALSE
  )
  cats <- unique(d$category)
  cli::cli_h1("llmimpute offline imputation methods")
  for (ct in cats) {
    cli::cli_h2(ct)
    sub <- d[d$category == ct, ]
    for (k in seq_len(nrow(sub)))
      cli::cli_bullets(c("*" = paste0(
        formatC(sub$method[k], width = 18L, flag = "-"), "  ", sub$best_for[k]
      )))
  }
  invisible(d$method)
}

# -- Auto-selector --------------------------------------------------------------

.lmi_select_method <- function(data, col) {
  vals    <- data[[col]]
  obs     <- vals[!is.na(vals)]
  n_obs   <- length(obs)
  is_num  <- is.numeric(vals)
  is_cat  <- is.character(vals) || is.factor(vals) || is.logical(vals)
  miss_rt <- if (length(vals)>0) sum(is.na(vals))/length(vals) else 0

  if (n_obs < 3L) return("mode")
  if (is_cat)     return("mode")
  if (is_num) {
    num_cols <- names(data)[vapply(data, is.numeric, logical(1L))]
    other_complete <- num_cols[num_cols != col &
      vapply(num_cols[num_cols != col], function(c) sum(is.na(data[[c]]))==0L, logical(1L))]
    if (n_obs >= 20L && length(other_complete) >= 2L) return("random_forest")
    if (n_obs >= 10L && length(other_complete) >= 1L) {
      cors <- vapply(other_complete, function(c) {
        both <- !is.na(data[[col]]) & !is.na(data[[c]])
        if (sum(both)<3L) return(0); abs(stats::cor(data[[col]][both], data[[c]][both]))
      }, numeric(1L))
      if (max(cors) > 0.5) return("ridge")
      if (max(cors) > 0.3) return("pmm")
    }
    if (miss_rt > 0.4) return("knn")
    if (abs(.lmi_skewness(obs)) > 1) return("median")
    return("mean")
  }
  "mode"
}

# -- Per-column dispatcher ------------------------------------------------------

.lmi_impute_column <- function(data, col, miss_idx, method, ctrl) {
  vals     <- data[[col]]
  obs_vals <- vals[!is.na(vals)]
  is_num   <- is.numeric(vals)

  # Numeric-only methods fall back to mode for categorical columns
  numeric_only <- c("lasso","ridge","bayesian_ridge","svr","linear",
                    "gradient_boost","pmm","knn","mean","median","locf","nocb")
  if (!is_num && method %in% numeric_only) method <- "mode"

  imputed_values <- switch(method,
    mean           = .imp_mean(vals, miss_idx),
    median         = .imp_median(vals, miss_idx),
    mode           = .imp_mode(vals, miss_idx),
    locf           = .imp_locf(vals, miss_idx),
    nocb           = .imp_nocb(vals, miss_idx),
    hotdeck        = .imp_hotdeck(data, col, miss_idx),
    pmm            = .imp_pmm(data, col, miss_idx),
    knn            = .imp_knn(data, col, miss_idx, k=ctrl$knn_k),
    linear         = .imp_linear(data, col, miss_idx),
    lasso          = .imp_lasso(data, col, miss_idx, lambda=ctrl$lambda),
    ridge          = .imp_ridge(data, col, miss_idx, lambda=ctrl$lambda),
    bayesian_ridge = .imp_bayesian_ridge(data, col, miss_idx, lambda=ctrl$lambda),
    svr            = .imp_svr(data, col, miss_idx),
    decision_tree  = .imp_tree(data, col, miss_idx, max_depth=ctrl$max_depth, n_trees=1L),
    random_forest  = .imp_tree(data, col, miss_idx, max_depth=ctrl$max_depth, n_trees=ctrl$n_trees),
    gradient_boost = .imp_gradient_boost(data, col, miss_idx, n_trees=ctrl$n_trees,
                                          max_depth=ctrl$max_depth, shrinkage=ctrl$shrinkage),
    .imp_median(vals, miss_idx)
  )
  data.frame(
    row       = miss_idx,
    col       = col,
    original  = NA_character_,
    imputed   = as.character(imputed_values),
    confidence = .lmi_method_confidence(method, length(obs_vals), length(vals)),
    reasoning = .lmi_method_reasoning(method, col, vals),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# CLASSICAL METHODS
# ==============================================================================

.imp_mean    <- function(vals, miss_idx) rep(round(mean(vals,na.rm=TRUE),6), length(miss_idx))
.imp_median  <- function(vals, miss_idx) rep(stats::median(vals,na.rm=TRUE), length(miss_idx))
.imp_mode    <- function(vals, miss_idx) rep(names(sort(table(vals[!is.na(vals)]),decreasing=TRUE))[1L], length(miss_idx))

.imp_locf <- function(vals, miss_idx) {
  f <- vals
  for (i in seq_along(f)) if (is.na(f[i]) && i>1L) f[i] <- f[i-1L]
  for (i in rev(seq_along(f))) if (is.na(f[i]) && i<length(f)) f[i] <- f[i+1L]
  f[miss_idx]
}

.imp_nocb <- function(vals, miss_idx) {
  f <- vals
  for (i in rev(seq_along(f))) if (is.na(f[i]) && i<length(f)) f[i] <- f[i+1L]
  for (i in seq_along(f))      if (is.na(f[i]) && i>1L)        f[i] <- f[i-1L]
  f[miss_idx]
}

.imp_hotdeck <- function(data, col, miss_idx) {
  obs <- data[[col]][!is.na(data[[col]])]
  if (!length(obs)) return(rep(NA_character_, length(miss_idx)))
  sample(obs, size=length(miss_idx), replace=TRUE)
}

.imp_pmm <- function(data, col, miss_idx) {
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_median(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask)
  if (length(cr)<3L) return(.imp_median(data[[col]], miss_idx))
  train   <- data[cr, c(col,predictors), drop=FALSE]
  formula <- stats::as.formula(paste(col, "~", paste(predictors, collapse="+")))
  fit     <- tryCatch(stats::lm(formula, data=train), error=function(e) NULL)
  if (is.null(fit)) return(.imp_median(data[[col]], miss_idx))
  obs_hat  <- stats::fitted(fit)
  obs_real <- data[[col]][cr]
  vapply(miss_idx, function(i) {
    rd <- data[i, predictors, drop=FALSE]; rd[is.na(rd)] <- 0
    ph <- tryCatch(stats::predict(fit, newdata=rd), error=function(e) stats::median(obs_real,na.rm=TRUE))
    obs_real[which.min(abs(obs_hat - ph))]
  }, numeric(1L))
}

# ==============================================================================
# KNN
# ==============================================================================

.imp_knn <- function(data, col, miss_idx, k=5L) {
  num_cols  <- names(data)[vapply(data, is.numeric, logical(1L))]
  feat_cols <- num_cols[num_cols != col]
  if (!length(feat_cols)) return(.imp_median(data[[col]], miss_idx))
  dmask <- !is.na(data[[col]]); for (fc in feat_cols) dmask <- dmask & !is.na(data[[fc]])
  donors <- which(dmask)
  if (!length(donors)) return(.imp_median(data[[col]], miss_idx))
  feat_mat  <- as.matrix(data[, feat_cols, drop=FALSE])
  col_means <- colMeans(feat_mat[donors,,drop=FALSE], na.rm=TRUE)
  col_sds   <- apply(feat_mat[donors,,drop=FALSE], 2L, stats::sd, na.rm=TRUE)
  col_sds[col_sds==0|is.na(col_sds)] <- 1
  scale_row <- function(r) (r - col_means) / col_sds
  donor_raw    <- feat_mat[donors,,drop=FALSE]
  donor_scaled <- if (length(feat_cols)==1L) matrix(scale_row(donor_raw[,1L]), ncol=1L)
                  else t(apply(donor_raw, 1L, scale_row))
  vapply(miss_idx, function(i) {
    qr <- feat_mat[i,,drop=TRUE]; qr[is.na(qr)] <- col_means[is.na(qr)]
    qs <- scale_row(qr)
    dm <- donor_scaled - matrix(qs, nrow(donor_scaled), length(qs), byrow=TRUE)
    nn <- donors[order(rowSums(dm^2))[seq_len(min(k,length(donors)))]]
    mean(as.numeric(data[[col]][nn]), na.rm=TRUE)
  }, numeric(1L))
}

# ==============================================================================
# LINEAR REGRESSION
# ==============================================================================

.imp_linear <- function(data, col, miss_idx) {
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_mean(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask)
  if (length(cr)<3L) return(.imp_mean(data[[col]], miss_idx))
  train   <- data[cr, c(col,predictors), drop=FALSE]
  formula <- stats::as.formula(paste(col, "~", paste(predictors, collapse="+")))
  fit     <- tryCatch(stats::lm(formula, data=train), error=function(e) NULL)
  if (is.null(fit)) return(.imp_mean(data[[col]], miss_idx))
  vapply(miss_idx, function(i) {
    rd <- data[i, predictors, drop=FALSE]; rd[is.na(rd)] <- 0
    tryCatch(as.numeric(stats::predict(fit, newdata=rd)),
             error=function(e) mean(data[[col]][cr],na.rm=TRUE))
  }, numeric(1L))
}

# ==============================================================================
# RIDGE  - closed form: beta = (X'X + lambda*I)^{-1} X'y
# ==============================================================================

.imp_ridge <- function(data, col, miss_idx, lambda=1.0) {
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_mean(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask); if (length(cr)<3L) return(.imp_mean(data[[col]], miss_idx))
  X   <- as.matrix(data[cr, predictors, drop=FALSE])
  X[] <- apply(X, 2L, as.numeric)
  Xmn <- colMeans(X); Xsd <- apply(X,2L,stats::sd); Xsd[Xsd==0] <- 1
  Xs  <- scale(X, center=Xmn, scale=Xsd)
  y   <- as.numeric(data[[col]][cr]); ymn <- mean(y,na.rm=TRUE); y <- y - ymn
  A   <- crossprod(Xs) + lambda * diag(ncol(Xs))
  beta <- tryCatch(solve(A, crossprod(Xs,y)), error=function(e) rep(0,ncol(Xs)))
  vapply(miss_idx, function(i) {
    xi <- as.numeric(data[i,predictors,drop=FALSE])
    xi[is.na(xi)] <- Xmn[is.na(xi)]; xi <- (xi-Xmn)/Xsd
    as.numeric(xi %*% beta) + ymn
  }, numeric(1L))
}

# ==============================================================================
# LASSO - coordinate descent
# ==============================================================================

.soft_thresh <- function(z, g) sign(z) * max(abs(z)-g, 0)

.imp_lasso <- function(data, col, miss_idx, lambda=1.0, max_iter=200L, tol=1e-4) {
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_mean(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask); if (length(cr)<3L) return(.imp_mean(data[[col]], miss_idx))
  X   <- as.matrix(data[cr,predictors,drop=FALSE])
  X[] <- apply(X, 2L, as.numeric)
  Xmn <- colMeans(X); Xsd <- apply(X,2L,stats::sd); Xsd[Xsd==0] <- 1
  Xs  <- scale(X, center=Xmn, scale=Xsd)
  y   <- as.numeric(data[[col]][cr]); ymn <- mean(y,na.rm=TRUE); y <- y - ymn
  p   <- ncol(Xs); n <- nrow(Xs); beta <- rep(0,p)
  for (iter in seq_len(max_iter)) {
    b0 <- beta
    for (j in seq_len(p)) {
      rj <- y - Xs[,-j,drop=FALSE] %*% beta[-j]
      beta[j] <- .soft_thresh(as.numeric(crossprod(Xs[,j],rj))/n, lambda/n)
    }
    if (max(abs(beta-b0)) < tol) break
  }
  vapply(miss_idx, function(i) {
    xi <- as.numeric(data[i,predictors,drop=FALSE])
    xi[is.na(xi)] <- Xmn[is.na(xi)]; xi <- (xi-Xmn)/Xsd
    as.numeric(xi %*% beta) + ymn
  }, numeric(1L))
}

# ==============================================================================
# BAYESIAN RIDGE - MacKay evidence approximation
# ==============================================================================

.imp_bayesian_ridge <- function(data, col, miss_idx, lambda=1.0, max_iter=100L, tol=1e-3) {
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_mean(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask); if (length(cr)<3L) return(.imp_mean(data[[col]], miss_idx))
  X   <- as.matrix(data[cr,predictors,drop=FALSE])
  X[] <- apply(X, 2L, as.numeric)
  Xmn <- colMeans(X); Xsd <- apply(X,2L,stats::sd); Xsd[Xsd==0] <- 1
  Xs  <- scale(X, center=Xmn, scale=Xsd)
  y   <- as.numeric(data[[col]][cr]); ymn <- mean(y,na.rm=TRUE); y <- y-ymn
  n   <- nrow(Xs); p <- ncol(Xs); alpha <- 1.0; beta_p <- lambda
  m   <- rep(0,p)
  for (iter in seq_len(max_iter)) {
    A    <- beta_p * crossprod(Xs) + alpha * diag(p)
    Ainv <- tryCatch(solve(A), error=function(e) diag(p)*1e-6)
    m    <- beta_p * Ainv %*% t(Xs) %*% y
    gamma      <- p - alpha * sum(diag(Ainv))
    alpha_new  <- max(gamma / as.numeric(crossprod(m)), 1e-10)
    resid      <- y - Xs %*% m
    beta_new   <- max((n-gamma) / as.numeric(crossprod(resid)), 1e-10)
    if (abs(alpha_new-alpha)<tol && abs(beta_new-beta_p)<tol) break
    alpha <- alpha_new; beta_p <- beta_new
  }
  vapply(miss_idx, function(i) {
    xi <- as.numeric(data[i,predictors,drop=FALSE])
    xi[is.na(xi)] <- Xmn[is.na(xi)]; xi <- (xi-Xmn)/Xsd
    as.numeric(xi %*% m) + ymn
  }, numeric(1L))
}

# ==============================================================================
# SVR - RBF kernel, gradient approximation of dual
# ==============================================================================

.rbf_kernel <- function(X1, X2, gamma) {
  sq1 <- rowSums(X1^2); sq2 <- rowSums(X2^2)
  D2  <- outer(sq1,sq2,"+") - 2*tcrossprod(X1,X2)
  exp(-gamma * D2)
}

.imp_svr <- function(data, col, miss_idx, C=1.0, eps=0.1, gamma=NULL, max_iter=200L) {
  if (!is.numeric(data[[col]])) return(.imp_mode(data[[col]], miss_idx))
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_mean(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask); if (length(cr)<3L) return(.imp_mean(data[[col]], miss_idx))
  X   <- as.matrix(data[cr,predictors,drop=FALSE])
  Xmn <- colMeans(X); Xsd <- apply(X,2L,stats::sd); Xsd[Xsd==0] <- 1
  Xs  <- scale(X, center=Xmn, scale=Xsd)
  y   <- data[[col]][cr]; ymn <- mean(y); y_s <- y - ymn
  if (is.null(gamma)) gamma <- 1/ncol(Xs)
  K     <- .rbf_kernel(Xs, Xs, gamma)
  alpha <- rep(0, nrow(Xs))
  for (iter in seq_len(max_iter)) {
    f      <- K %*% alpha
    grad   <- f - y_s
    err    <- abs(grad) - eps
    update <- ifelse(err>0, -sign(grad)*0.01*err, 0)
    alpha  <- pmax(pmin(alpha+update, C), -C)
  }
  bias <- mean(y_s - K %*% alpha)
  vapply(miss_idx, function(i) {
    xi <- as.numeric(data[i,predictors,drop=FALSE])
    xi[is.na(xi)] <- Xmn[is.na(xi)]; xi <- (xi-Xmn)/Xsd
    k_vec <- .rbf_kernel(matrix(xi,nrow=1L), Xs, gamma)[1L,]
    as.numeric(k_vec %*% alpha) + bias + ymn
  }, numeric(1L))
}

# ==============================================================================
# CART TREE  (variance reduction / Gini splitting)
# ==============================================================================

.encode_features <- function(data, feat_cols) {
  if (!length(feat_cols)) return(list(X=matrix(0, nrow(data), 0)))
  parts <- lapply(feat_cols, function(col) {
    v <- data[[col]]
    if (is.numeric(v)) { mn <- mean(v,na.rm=TRUE); v[is.na(v)] <- mn; matrix(v,ncol=1L) }
    else {
      lev <- sort(unique(v[!is.na(v)])); v[is.na(v)] <- lev[1L]
      if (length(lev)<=1L) return(matrix(0,length(v),0))
      do.call(cbind, lapply(lev[-1L], function(l) as.numeric(v==l)))
    }
  })
  list(X = do.call(cbind, parts))
}

.safe_var   <- function(x) { if (length(x) < 2L) return(0); v <- stats::var(x); if (is.na(v)) 0 else v }
.var_gain   <- function(y,l,r) { n<-length(y); .safe_var(y)-(length(l)/n)*.safe_var(l)-(length(r)/n)*.safe_var(r) }
.gini_imp   <- function(y) { p<-table(y)/length(y); 1-sum(p^2) }
.gini_gain  <- function(y,l,r) .gini_imp(y)-(length(l)/length(y))*.gini_imp(l)-(length(r)/length(y))*.gini_imp(r)

.build_tree <- function(X, y, max_depth, is_cat, depth=0L) {
  n <- length(y)
  lv <- if (is_cat) as.integer(names(sort(table(y),decreasing=TRUE))[1L]) else mean(y)
  if (depth>=max_depth || n<=5L || length(unique(y))==1L) return(list(leaf=TRUE,value=lv))
  best <- list(gain=-Inf, feat=NA, thresh=NA)
  for (j in seq_len(ncol(X))) {
    vals <- sort(unique(X[,j])); if (length(vals)<2L) next
    for (thr in (vals[-length(vals)]+vals[-1L])/2) {
      l <- y[X[,j]<=thr]; r <- y[X[,j]>thr]
      if (!length(l)||!length(r)) next
      g <- if (is_cat) .gini_gain(y,l,r) else .var_gain(y,l,r)
      if (g > best$gain) best <- list(gain=g, feat=j, thresh=thr)
    }
  }
  if (is.na(best$feat)) return(list(leaf=TRUE,value=lv))
  lm <- X[,best$feat]<=best$thresh; rm <- !lm
  list(leaf=FALSE, feat=best$feat, thresh=best$thresh,
       left=.build_tree(X[lm,,drop=F],y[lm],max_depth,is_cat,depth+1L),
       right=.build_tree(X[rm,,drop=F],y[rm],max_depth,is_cat,depth+1L))
}

.predict_tree <- function(tree, X) {
  if (tree$leaf) return(rep(tree$value, nrow(X)))
  lm <- X[,tree$feat]<=tree$thresh; out <- numeric(nrow(X))
  if (any(lm))  out[lm]  <- .predict_tree(tree$left,  X[lm,,drop=F])
  if (any(!lm)) out[!lm] <- .predict_tree(tree$right, X[!lm,,drop=F])
  out
}

.imp_tree <- function(data, col, miss_idx, max_depth=4L, n_trees=1L) {
  is_cat   <- !is.numeric(data[[col]])
  num_cols <- names(data)[vapply(data, is.numeric, logical(1L))]
  cat_cols <- names(data)[vapply(data, function(v) is.character(v)||is.factor(v), logical(1L))]
  feats    <- c(num_cols[num_cols!=col], cat_cols[cat_cols!=col])
  cmask    <- !is.na(data[[col]]); for (p in feats) cmask <- cmask & !is.na(data[[p]])
  cr       <- which(cmask)
  if (length(cr)<5L) return(if(is_cat).imp_mode(data[[col]],miss_idx) else .imp_mean(data[[col]],miss_idx))
  enc     <- .encode_features(data, feats)
  X_tr    <- enc$X[cr,,drop=FALSE]
  y_tr    <- if (is_cat) as.integer(factor(data[[col]][cr])) else data[[col]][cr]
  X_pred  <- enc$X[miss_idx,,drop=FALSE]
  if (ncol(X_tr)==0) return(if(is_cat).imp_mode(data[[col]],miss_idx) else .imp_mean(data[[col]],miss_idx))
  n_tr    <- nrow(X_tr); n_ft <- ncol(X_tr); m_try <- max(1L, floor(sqrt(n_ft)))
  preds_list <- lapply(seq_len(n_trees), function(t) {
    bi  <- if (n_trees>1L) sample(n_tr, n_tr, replace=TRUE) else seq_len(n_tr)
    fi  <- if (n_trees>1L) sort(sample(n_ft, m_try)) else seq_len(n_ft)
    tree <- .build_tree(X_tr[bi, fi, drop=F], y_tr[bi], max_depth, is_cat)
    .predict_tree(tree, X_pred[, fi, drop=F])
  })
  if (n_trees==1L) return(preds_list[[1L]])
  pmat <- do.call(cbind, preds_list)
  if (is_cat) apply(pmat,1L,function(r){tbl<-table(r);as.integer(names(sort(tbl,decreasing=TRUE))[1L])})
  else rowMeans(pmat)
}

# ==============================================================================
# GRADIENT BOOSTING
# ==============================================================================

.imp_gradient_boost <- function(data, col, miss_idx, n_trees=50L, max_depth=2L, shrinkage=0.1) {
  if (!is.numeric(data[[col]])) return(.imp_mode(data[[col]], miss_idx))
  num_cols   <- names(data)[vapply(data, is.numeric, logical(1L))]
  predictors <- num_cols[num_cols != col]
  if (!length(predictors)) return(.imp_mean(data[[col]], miss_idx))
  cmask <- !is.na(data[[col]]); for (p in predictors) cmask <- cmask & !is.na(data[[p]])
  cmask[is.na(cmask)] <- FALSE
  cr <- which(cmask); if (length(cr)<5L) return(.imp_mean(data[[col]], miss_idx))
  enc    <- .encode_features(data, predictors)
  X_tr   <- enc$X[cr,,drop=FALSE]; y_tr <- data[[col]][cr]
  X_pred <- enc$X[miss_idx,,drop=FALSE]
  if (ncol(X_tr)==0) return(.imp_mean(data[[col]], miss_idx))
  F0 <- mean(y_tr); F_tr <- rep(F0,length(y_tr)); F_pred <- rep(F0,length(miss_idx))
  for (t in seq_len(n_trees)) {
    tree   <- .build_tree(X_tr, y_tr-F_tr, max_depth=max_depth, is_cat=FALSE)
    F_tr   <- F_tr   + shrinkage * .predict_tree(tree, X_tr)
    F_pred <- F_pred + shrinkage * .predict_tree(tree, X_pred)
  }
  F_pred
}

# ==============================================================================
# MATRIX METHODS - missforest / pca_impute / softimpute
# ==============================================================================

.imp_matrix_method <- function(data_work, method, target_cols, miss_info,
                                n_trees, max_depth, n_iter, rank, verbose) {
  switch(method,
    missforest = .imp_missforest(data_work, target_cols, miss_info, n_trees, max_depth, n_iter, verbose),
    pca_impute = .imp_pca_impute(data_work, target_cols, miss_info, rank, n_iter, verbose),
    softimpute = .imp_softimpute(data_work, target_cols, miss_info, rank, n_iter, verbose)
  )
}

.imp_missforest <- function(data, cols, miss_info, n_trees, max_depth, n_iter, verbose) {
  data_imp <- data
  for (col in cols) {
    idx <- which(is.na(data_imp[[col]])); if (!length(idx)) next
    data_imp[[col]][idx] <- if (is.numeric(data[[col]])) mean(data[[col]],na.rm=TRUE)
    else names(sort(table(data[[col]]),decreasing=TRUE))[1L]
  }
  ctrl <- list(knn_k=5L,n_trees=n_trees,max_depth=max_depth,shrinkage=0.1,n_iter=n_iter,lambda=1.0)
  for (iter in seq_len(n_iter)) {
    prev <- data_imp
    for (col in cols) {
      mi  <- miss_info$row[miss_info$col==col]; if (!length(mi)) next
      imp <- .lmi_impute_column(data_imp, col, mi, "random_forest", ctrl)
      oc  <- class(data_imp[[col]])[1L]
      data_imp[[col]][mi] <- tryCatch(switch(oc,
        numeric=as.numeric(imp$imputed),integer=as.integer(imp$imputed),
        logical=as.logical(imp$imputed),imp$imputed),error=function(e) imp$imputed)
    }
    num_c <- cols[vapply(cols,function(c) is.numeric(data_imp[[c]]),logical(1L))]
    if (length(num_c)) {
      rmsd <- mean(vapply(num_c,function(c)
        mean((as.numeric(data_imp[[c]])-as.numeric(prev[[c]]))^2,na.rm=TRUE),numeric(1L)))
      if (verbose) cli::cli_inform(paste0("  missforest iter ",iter," RMSD=",round(rmsd,6)))
      if (rmsd < 1e-6) break
    }
  }
  data_imp
}

.imp_pca_impute <- function(data, cols, miss_info, rank, n_iter, verbose) {
  num_cols <- cols[vapply(cols,function(c) is.numeric(data[[c]]),logical(1L))]
  if (!length(num_cols)) {
    for (col in cols) { idx<-miss_info$row[miss_info$col==col]; if(length(idx)) data[[col]][idx]<-.imp_mode(data[[col]],idx) }
    return(data)
  }
  M    <- as.matrix(data[,num_cols,drop=FALSE]); mask <- is.na(M)
  cmns <- colMeans(M,na.rm=TRUE); for(j in seq_len(ncol(M))) M[mask[,j],j] <- cmns[j]
  for (iter in seq_len(n_iter)) {
    Mp <- M; sv <- tryCatch(svd(M,nu=rank,nv=rank),error=function(e) NULL); if(is.null(sv)) break
    r  <- min(rank,length(sv$d))
    Mh <- sv$u[,seq_len(r),drop=F] %*% diag(sv$d[seq_len(r)],r,r) %*% t(sv$v[,seq_len(r),drop=F])
    M[mask] <- Mh[mask]; rmsd <- sqrt(mean((M-Mp)^2))
    if (verbose) cli::cli_inform(paste0("  pca_impute iter ",iter," RMSD=",round(rmsd,6)))
    if (rmsd<1e-6) break
  }
  for (j in seq_along(num_cols)) data[[num_cols[j]]] <- M[,j]
  for (col in setdiff(cols,num_cols)) { idx<-miss_info$row[miss_info$col==col]; if(length(idx)) data[[col]][idx]<-.imp_mode(data[[col]],idx) }
  data
}

.imp_softimpute <- function(data, cols, miss_info, rank, n_iter, verbose) {
  num_cols <- cols[vapply(cols,function(c) is.numeric(data[[c]]),logical(1L))]
  if (!length(num_cols)) {
    for (col in cols) { idx<-miss_info$row[miss_info$col==col]; if(length(idx)) data[[col]][idx]<-.imp_mode(data[[col]],idx) }
    return(data)
  }
  M    <- as.matrix(data[,num_cols,drop=FALSE]); mask <- is.na(M)
  cmns <- colMeans(M,na.rm=TRUE); for(j in seq_len(ncol(M))) M[mask[,j],j] <- cmns[j]
  sv0  <- tryCatch(svd(M,nu=1L,nv=1L)$d[1L],error=function(e) 1); lam <- sv0/5
  for (iter in seq_len(n_iter)) {
    Mp <- M; sv <- tryCatch(svd(M),error=function(e) NULL); if(is.null(sv)) break
    dt <- pmax(sv$d-lam, 0); r <- min(sum(dt>0), rank); if(r==0) break
    Mh <- sv$u[,seq_len(r),drop=F] %*% diag(dt[seq_len(r)],r,r) %*% t(sv$v[,seq_len(r),drop=F])
    M[mask] <- Mh[mask]; lam <- lam*0.9; rmsd <- sqrt(mean((M-Mp)^2))
    if (verbose) cli::cli_inform(paste0("  softimpute iter ",iter," RMSD=",round(rmsd,6)))
    if (rmsd<1e-6) break
  }
  for (j in seq_along(num_cols)) data[[num_cols[j]]] <- M[,j]
  for (col in setdiff(cols,num_cols)) { idx<-miss_info$row[miss_info$col==col]; if(length(idx)) data[[col]][idx]<-.imp_mode(data[[col]],idx) }
  data
}

# ==============================================================================
# RESULT BUILDERS
# ==============================================================================

.build_imp_df <- function(miss_info, data_imputed, method) {
  if (is.null(miss_info)||nrow(miss_info)==0L) return(.empty_imputations())
  data.frame(
    row       = miss_info$row,
    col       = miss_info$col,
    original  = NA_character_,
    imputed   = vapply(seq_len(nrow(miss_info)),function(k)
      as.character(data_imputed[[miss_info$col[k]]][miss_info$row[k]]),character(1L)),
    confidence = vapply(miss_info$col,function(col)
      .lmi_method_confidence(method, sum(!is.na(data_imputed[[col]])), nrow(data_imputed)),numeric(1L)),
    reasoning = paste0("Imputed via ", method, "."),
    stringsAsFactors = FALSE
  )
}

.build_result <- function(data_imputed, data_orig, imp_df, miss_info, method, call) {
  structure(list(
    data        = data_imputed,
    imputations = imp_df %||% .empty_imputations(),
    suspicious  = NULL,
    summary     = list(n_rows=nrow(data_orig), n_cols=ncol(data_orig),
                       n_missing=nrow(miss_info),
                       n_imputed=if(!is.null(imp_df)) nrow(imp_df) else 0L,
                       n_suspicious=0L, cols_affected=unique(miss_info$col),
                       domain="offline", model=paste0("offline/",method),
                       timestamp=Sys.time()),
    call = call), class="lmi_result")
}

# ==============================================================================
# CONFIDENCE & REASONING
# ==============================================================================

.lmi_method_confidence <- function(method, n_obs, n_total) {
  base <- switch(method,
    softimpute=88, missforest=86, random_forest=85, gradient_boost=83,
    bayesian_ridge=80, pca_impute=79, svr=78, ridge=77, pmm=76, lasso=75,
    knn=72, decision_tree=70, linear=68, median=68, mean=65, mode=62,
    hotdeck=60, locf=55, nocb=54, 60)
  round(base * min((n_obs/max(n_total,1L))*1.5, 1))
}

.lmi_method_reasoning <- function(method, col, vals) {
  obs <- vals[!is.na(vals)]; n <- length(obs)
  switch(method,
    mean           = sprintf("Column mean (%.4g) across %d obs.", mean(obs,na.rm=TRUE), n),
    median         = sprintf("Column median (%.4g); robust to outliers.", stats::median(obs,na.rm=TRUE)),
    mode           = { tbl<-sort(table(obs),decreasing=TRUE); sprintf("Mode '%s' (%d/%d obs).",names(tbl)[1L],tbl[[1L]],n) },
    locf           = "Last observed value carried forward (LOCF).",
    nocb           = "Next observed value carried backward (NOCB).",
    hotdeck        = "Random draw from observed values (hot deck).",
    pmm            = "Predictive mean matching via OLS - returns nearest observed value.",
    knn            = "k-NN (k=5) on scaled numeric features.",
    linear         = "Multivariate OLS regression on complete numeric predictors.",
    lasso          = "L1-penalised regression (Lasso, coordinate descent).",
    ridge          = "L2-penalised regression (Ridge, closed-form solution).",
    bayesian_ridge = "Bayesian ridge with evidence-approximation hyperparameters.",
    svr            = "Support Vector Regression with RBF kernel.",
    decision_tree  = "Single CART regression/classification tree.",
    random_forest  = "Bootstrap-aggregated CART ensemble (Random Forest).",
    gradient_boost = "Functional gradient descent with shallow CART trees.",
    missforest     = "Iterative random forest imputation (MissForest algorithm).",
    pca_impute     = "Low-rank PCA reconstruction via iterative SVD.",
    softimpute     = "Nuclear-norm minimisation via singular value thresholding (SoftImpute).",
    "Statistical fallback.")
}

.lmi_skewness <- function(x) {
  x<-x[!is.na(x)]; n<-length(x); if(n<3L) return(0)
  mu<-mean(x); s<-stats::sd(x); if(s==0) return(0)
  (sum((x-mu)^3)/n)/s^3
}
