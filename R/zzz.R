# nocov start
.onLoad <- function(...) {
  # Register S7 methods (e.g. those inherited from vecvec::class_vecvec, plus
  # any `S7::method<-` assignments made by this package).
  S7::methods_register()

  # Register vec_ptype2()/vec_cast() so `distribution` participates in vctrs'
  # coercion system, mirroring mixtime's `class_mixtime` registration.
  # `f_cast_to` is used for casting other types *to* a distribution
  # (`vec_cast.<class>.*`), and `f_cast_from` for casting a distribution to
  # other types (`vec_cast.*.<class>`).
  vecvec::vecvec_register(
    class_distribution,
    f_ptype2 = vec_ptype2_distribution,
    f_cast_to = vec_cast_to_distribution,
    f_cast_from = vec_cast_from_distribution
  )

  # Coercion methods for the variates of unfurled distributions
  subvec::sv_register(class_variates)
  register_variates_coercion()

  # vctrs dispatches these on the first class only, which is the S7 class name.
  # Casting between distributions and restoring them keep the variate names
  # (vecvec_register() registers a cast between distributions that returns
  # `x` unchanged, which this replaces).
  register_s3_method(
    "vctrs", "vec_cast",
    "distributional::distribution.distributional::distribution",
    vec_cast_to_distribution
  )
  register_s3_method(
    "vctrs", "vec_restore", "distributional::distribution",
    vec_restore_distribution
  )
  register_s3_method(
    "vctrs", "vec_ptype", "distributional::distribution",
    vec_ptype_distribution
  )
  register_s3_method(
    "vctrs", "vec_ptype_abbr", "distributional::distribution",
    vec_ptype_abbr_distribution
  )
  register_s3_method(
    "vctrs", "vec_ptype_full", "distributional::distribution",
    vec_ptype_full_distribution
  )
  register_s3_method(
    "vctrs", "vec_ptype_abbr", "distributional::variates",
    function(x, ...) "variates"
  )

  if (getRversion() >= "4.3.0") {
    register_s3_method("base", "chooseOpsMethod", "dist_default")
    register_s3_method("base", "chooseOpsMethod", "distributional::variates")
  }
  invisible()
}

# sv_register() only registers coercion with the types vctrs has methods for,
# so register the variates with distributions here, using subvec's defaults
# (sv_register()'s default arguments): a distribution vector of univariate
# distributions is wrapped in the variates, and a variates vector of
# univariate distributions is cast to a distribution (the variates of
# marginal distributions are only given explicitly, by marginals()).
register_variates_coercion <- function() {
  defaults <- formals(subvec::sv_register)
  ns <- asNamespace("subvec")
  f_ptype2 <- eval(defaults$f_ptype2, ns)
  f_cast_to <- eval(defaults$f_cast_to, ns)
  f_cast_from <- eval(defaults$f_cast_from, ns)
  cls <- "distributional::variates"
  dist <- "distributional::distribution"
  register_s3_method("vctrs", "vec_ptype2", paste0(cls, ".", dist), f_ptype2)
  register_s3_method("vctrs", "vec_ptype2", paste0(dist, ".", cls), f_ptype2)
  register_s3_method("vctrs", "vec_cast", paste0(cls, ".", dist), f_cast_to)
  register_s3_method("vctrs", "vec_cast", paste0(dist, ".", cls), f_cast_from)
}

register_s3_method <- function(pkg, generic, class, fun = NULL) {
  stopifnot(is.character(pkg), length(pkg) == 1)
  stopifnot(is.character(generic), length(generic) == 1)
  stopifnot(is.character(class), length(class) == 1)

  if (is.null(fun)) {
    fun <- get(paste0(generic, ".", class), envir = parent.frame())
  } else {
    stopifnot(is.function(fun))
  }

  if (pkg %in% loadedNamespaces()) {
    registerS3method(generic, class, fun, envir = asNamespace(pkg))
  }

  # Always register hook in case package is later unloaded & reloaded
  setHook(
    packageEvent(pkg, "onLoad"),
    function(...) {
      registerS3method(generic, class, fun, envir = asNamespace(pkg))
    }
  )
}
# nocov end

# Remove the local copies of operators left by `S7::method<-`
S7::S7_on_build()
