#' Run ISPSO calibration
#'
#' Runs the ISPSO optimization algorithm for SWAT+ parameter calibration using
#' the provided configuration.
#'
#' @param config List. SWATIA configuration object.
#' @param init_x Numeric vector, optional. Initial parameter vector for warm
#'   start.
#'
#' @return List. Optimization results.
#' @export
run_ispso <- function(config, init_x = NULL) {
  unlink(
    Sys.glob(sprintf("%s*", config$worker_dir_prefix)),
    recursive = FALSE,
    force = TRUE
  )

  nworkers <- min(config$control$S, parallelly::availableCores())
  ndim <- length(config$par)

  check_calibration_cal(config$template_dir, names(config$par))

  for (i in seq_len(nworkers)) {
    worker_dir <- sprintf("%s%d", config$worker_dir_prefix, i)
    copy_dir(config$template_dir, worker_dir)
    update_print_prt(worker_dir, config$interval)
  }

  utils::write.table(
    sprintf(
      "run,obj_c,obj_v,%s",
      paste(paste0("x_", names(config$par)), collapse = ",")
    ),
    config$obj_file,
    quote = FALSE,
    row.names = FALSE,
    col.names = FALSE
  )

  bounds <- lapply(config$par, function(x) c(0, 1))

  if (is.null(config$control$cluster)) {
    config$control$cluster <- cl <- parallel::makeCluster(nworkers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
  } else {
    cl <- config$control$cluster
  }

  parallel::clusterExport(
    cl,
    c(
      "run_swatplus",
      "update_calibration_cal",
      "run_swatplus_in_dir",
      "extract_sim"
    ),
    envir = environment()
  )

  ret <- ispso::ispso(
    function(x, opt) run_swatplus(config, x, opt),
    bounds,
    config$control,
    init_pos = init_x
  )

  invisible(ret)
}
