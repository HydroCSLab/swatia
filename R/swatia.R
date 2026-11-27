#' SWATIA command-line interface
#'
#' Entry point for the SWATIA command-line interface. Parses command-line
#' arguments and dispatches subcommands.
#'
#' @param args Character vector. Command-line arguments. Defaults to
#'   \code{commandArgs(trailingOnly = TRUE)}.
#'
#' @return Invisibly returns NULL.
#' @export
swatia <- function(args = commandArgs(trailingOnly = TRUE)) {
  print_usage <- function(status = 1L) {
    cat(
      "SWATIA ",
      as.character(packageVersion("swatia")),
      "

Usage: swatia [options] <command> [args]

Options:
  -c, --config=PATH    Path to configuration file (default: ./config.R)
  -h, --help           Show this help message

Commands:
  run-ispso    [par.txt]
  run-par       par.txt
  run-best     [obj.txt]
  get-best-obj [obj.txt]
  get-best-x   [obj.txt]
  get-best-par [obj.txt]
",
      sep = ""
    )
    status
  }

  parse_args <- function(args) {
    # Accept: --config=PATH or --config PATH
    config <- NULL
    i <- 1
    while (i <= length(args)) {
      a <- args[[i]]
      if (startsWith(a, "--config=")) {
        config <- sub("^--config=", "", a)
        args <- args[-i]
        next
      }
      if (a == "-c") {
        if (i == length(args)) {
          stop("Missing value after -c")
        }
        config <- args[[i + 1]]
        args <- args[-c(i, i + 1)]
        next
      }
      if (a == "--config") {
        if (i == length(args)) {
          stop("Missing value after --config")
        }
        config <- args[[i + 1]]
        args <- args[-c(i, i + 1)]
        next
      }
      i <- i + 1
    }

    if (is.null(config)) {
      if (file.exists("config.R")) {
        message("Using default config: ./config.R")
        config <- "config.R"
      } else {
        stop("Missing required option: -c or --config=PATH")
      }
    }

    if (length(args) < 1) {
      stop("Missing subcommand")
    }
    cmd <- chartr("-", "_", args[[1]])
    rest <- args[-1]

    list(config = config, cmd = cmd, rest = rest)
  }

  if (length(args) == 0 || any(args %in% c("-h", "--help"))) {
    return(print_usage(0L))
  }

  pa <- parse_args(args)
  config <- load_config(pa$config)

  if (length(pa$rest) > 1) {
    stop("Too many arguments")
  }

  if (pa$cmd %in% c("run_ispso", "run_par")) {
    par_file <- if (length(pa$rest) >= 1) pa$rest[[1]] else NULL
    if (is.null(par_file)) {
      if (pa$cmd == "run_par") {
        stop("Missing required argument: par.txt")
      }
      x <- NULL
    } else {
      par <- utils::read.table(
        par_file,
        sep = "=",
        strip.white = TRUE
      )
      colnames(par) <- c("par", "val")
      x <- c()
      for (par_name in names(config$par)) {
        val <- par[par$par == par_name, "val"]
        rng <- config$par[[par]]$range
        x <- c(x, (val - rng[1]) / (rng[2] - rng[1]))
      }
      if (pa$cmd == "run_ispso") {
        x <- matrix(x, 1)
      }
    }
  } else {
    obj_file <- if (length(pa$rest) >= 1) {
      pa$rest[[1]]
    } else {
      config$obj_file
    }
  }

  status <- switch(
    pa$cmd,
    run_ispso = {
      run_ispso(config, x)
      0L
    },
    run_par = {
      run_swatplus(config, x)
      0L
    },
    run_best = {
      run_swatplus(config, unlist(get_best_x(obj_file)))
      0L
    },
    get_best_obj = {
      cat(get_best_obj(obj_file), sep = "\n")
      0L
    },
    get_best_x = {
      print_list(get_best_x(obj_file))
      0L
    },
    get_best_par = {
      print_list(get_best_par(config, obj_file))
      0L
    },
    {
      stop(sprintf("Unknown subcommand: %s", pa$cmd))
    }
  )

  invisible(status)
}
