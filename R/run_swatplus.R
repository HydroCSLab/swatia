#' Evaluate the objective function
#'
#' Updates parameters, runs SWAT+, extracts simulated discharge, computes
#' calibration and validation objective values, and records results.
#'
#' @param config List. SWATIA configuration object.
#' @param x Numeric vector. Normalized parameter values in \code{[0, 1]}.
#' @param opt List, optional. Runtime options (e.g., worker ID, iteration, run
#'   number).
#'
#' @return Numeric scalar. Calibration objective value.
#' @keywords internal
run_swatplus <- function(config, x, opt = NULL) {
  x[x < 0] <- 0
  x[x > 1] <- 1
  par_min <- sapply(config$par, function(x) x$range[1])
  par_max <- sapply(config$par, function(x) x$range[2])

  par_val <- data.frame(
    parameter = names(config$par),
    change_type = vapply(config$par, `[[`, character(1), "change_type"),
    value = par_min + (par_max - par_min) * x,
    row.names = NULL
  )

  if (is.null(opt)) {
    dir <- config$best_worker_dir
    if (!file.exists(dir)) {
      copy_dir(config$template_dir, dir)
      update_print_prt(dir, config$interval)
    }
    sim_file <- config$best_sim_file
  } else {
    dir <- sprintf("%s%d", config$worker_dir_prefix, opt$worker_id)
    run <- opt$run
    sim_file <- config$fmt_sim_file(run)
  }

  update_calibration_cal(dir, par_val)

  swatplus_bin <- config$swatplus_bin %||% "swatplus"
  run_swatplus_in_dir(dir, swatplus_bin)

  interval <- config$interval
  chaid <- sprintf("cha%03d", config$chaid)

  sim <- extract_sim(dir, interval, chaid, sim_file)
  sim_c <- sim[1:config$num_obs_c]
  sim_v <- sim[(config$num_obs_c + 1):config$num_obs]
  obj_c <- config$calc_obj(config$obs_c, sim_c)
  obj_v <- config$calc_obj(config$obs_v, sim_v)

  if (is.null(opt)) {
    utils::write.table(
      c(
        sprintf(
          "run,obj_c,obj_v,%s",
          paste(paste0("x_", names(config$par)), collapse = ",")
        ),
        sprintf(
          "best,%f,%f,%s",
          obj_c,
          obj_v,
          paste(x, collapse = ",")
        )
      ),
      config$best_obj_file,
      quote = FALSE,
      row.names = FALSE,
      col.names = FALSE
    )
  } else {
    utils::write.table(
      sprintf("%d,%f,%f,%s", run, obj_c, obj_v, paste(x, collapse = ",")),
      config$obj_file,
      quote = FALSE,
      row.names = FALSE,
      col.names = FALSE,
      append = TRUE
    )
  }

  obj_c
}

#' Run SWAT+ in a directory
#'
#' Executes the SWAT+ model in the specified directory.
#'
#' @param dir Character. Path to a SWAT+ TxtInOut_* directory.
#' @param swatplus_bin Character. Path to the SWAT+ binary.
#'
#' @return Exit status from \code{system2()}.
#' @keywords internal
run_swatplus_in_dir <- function(dir, swatplus_bin = "swatplus") {
  old <- getwd()
  on.exit(setwd(old))
  setwd(dir)
  system2(swatplus_bin)
}
