#' @title Bring survey responses into long format
#'
#' @description
#' Survey platforms and fieldwork agencies usually return one row per
#' respondent, with one column per vignette rating. Analysis needs one row per
#' respondent per vignette, with the attribute levels of the vignette that was
#' rated. `fs_responses()` makes that conversion by matching each rating
#' column to the vignette it refers to, using the schedule from [fs_assign()]
#' or the design from [fs_defficient()].
#'
#' @param data A data frame with one row per respondent, as exported by the
#'   survey platform. Columns other than `ratings` (and `block`) are treated
#'   as respondent characteristics and repeated on every row of that
#'   respondent.
#' @param design Either an `fs_assignment` schedule from [fs_assign()], when
#'   the schedule decided which respondent saw which vignettes in which order,
#'   or an `fs_design` from [fs_defficient()] (or a data frame of vignettes),
#'   when the survey platform allocated blocks itself.
#' @param ratings A character vector naming the rating columns of `data`, one
#'   per vignette a respondent rated, in the order described under `by`.
#' @param id The name of the column of `data` that identifies respondents.
#'   With a schedule its values must be the respondent numbers of the
#'   schedule. If `NULL`, a column called `respondent` is used when there is
#'   one, and otherwise the rows of `data` are taken to be respondents 1, 2,
#'   and so on.
#' @param block The name of the column of `data` that records the block each
#'   respondent answered. Needed when `design` is a design with more than one
#'   block; ignored for a schedule, which already says so.
#' @param by What the order of `ratings` refers to. `"position"` (the
#'   default): the first column is the vignette a respondent saw first, the
#'   second the one seen second, and so on, as in a schedule from
#'   [fs_assign()]. `"vignette"`: the first column is the first vignette of
#'   the respondent's block in the design, whatever position it was shown
#'   in. This is how a Qualtrics Loop & Merge export is organised when the
#'   loop is randomised by the platform, and it matches the row order written
#'   by [fs_export()]. With a design rather than a schedule, `"position"`
#'   means that the vignettes were shown in design order.
#' @param name The name of the response column in the result.
#' @param scale A numeric vector of length two giving the bounds of the
#'   rating scale, such as `c(0, 10)`. Ratings outside it are an error. It is
#'   stored with the result, so that [fs_betareg()] uses it without being told.
#'   Use `NULL` for yes/no responses.
#' @param na What to do with missing ratings: `"drop"` (the default) removes
#'   those rows and reports how many there were; `"keep"` keeps them.
#'
#' @return An object of class `fs_responses`, a data frame with one row per
#'   respondent and vignette and columns `respondent`, `block`, `position`,
#'   `vignette`, the attributes, the response and the respondent
#'   characteristics. Attributes given as character levels in the design
#'   become factors whose levels follow the design, so the first level listed
#'   in [fs_defficient()] is the reference category in a regression. The
#'   result remembers the name of the respondent column, the rating scale and
#'   the response name, so that [fs_betareg()] and [fs_logit()] cluster
#'   standard errors by respondent, and [fs_betareg()] uses the scale, when
#'   these are not given. Missing ratings are recorded for
#'   [fs_check_responses()].
#'
#' @seealso [fs_check_responses()] for screening the responses,
#'   [fs_assign()] and [fs_export()] for the schedule and the files sent to
#'   the survey platform.
#'
#' @export
#' @examples
#' design <- fs_defficient(list(price = c(500, 800), quality = c("low", "high"),
#'                              speed = c("slow", "fast")),
#'                         n_vignettes = 4, seed = 1, verbose = FALSE)
#' schedule <- fs_assign(design, n_respondents = 3, seed = 1)
#'
#' # What comes back from the survey: one row per respondent
#' raw <- data.frame(respondent = 1:3, age = c(34, 51, 27),
#'                   q1 = c(7, 3, 5), q2 = c(4, 6, 8),
#'                   q3 = c(9, 2, NA), q4 = c(5, 5, 6))
#'
#' resp <- fs_responses(raw, schedule, ratings = c("q1", "q2", "q3", "q4"))
#' head(resp)
fs_responses <- function(data,
                         design,
                         ratings,
                         id = NULL,
                         block = NULL,
                         by = c("position", "vignette"),
                         name = "rating",
                         scale = c(0, 10),
                         na = c("drop", "keep")) {
  by <- match.arg(by)
  na <- match.arg(na)
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("`data` must be a data frame with one row per respondent.",
         call. = FALSE)
  }
  if (!is.data.frame(design)) {
    stop("`design` must be an fs_assignment schedule or an fs_design.",
         call. = FALSE)
  }
  if (!is.character(ratings) || length(ratings) == 0L || anyNA(ratings)) {
    stop("`ratings` must be a character vector of column names.",
         call. = FALSE)
  }
  absent <- setdiff(ratings, names(data))
  if (length(absent) > 0L) {
    stop("Rating column(s) not found in `data`: ",
         paste(absent, collapse = ", "), ".", call. = FALSE)
  }
  if (anyDuplicated(ratings)) {
    stop("`ratings` names the same column more than once.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || !nzchar(name)) {
    stop("`name` must be a single non-empty string.", call. = FALSE)
  }
  if (!is.null(scale) && (!is.numeric(scale) || length(scale) != 2L ||
                          anyNA(scale) || scale[2L] <= scale[1L])) {
    stop("`scale` must be NULL or a numeric vector of length two with ",
         "scale[1] < scale[2].", call. = FALSE)
  }

  ## ---- Respondent identifiers -------------------------------------------
  if (is.null(id)) {
    if ("respondent" %in% names(data)) {
      id <- "respondent"
    }
  }
  if (is.null(id)) {
    ids <- seq_len(nrow(data))
    message("No `id` column given; rows of `data` are taken to be ",
            "respondents 1 to ", nrow(data), ".")
  } else {
    if (!is.character(id) || length(id) != 1L || !id %in% names(data)) {
      stop("`id` must name a column of `data`.", call. = FALSE)
    }
    ids <- data[[id]]
    if (anyNA(ids)) {
      stop("The id column contains missing values.", call. = FALSE)
    }
  }
  if (anyDuplicated(ids)) {
    stop("Respondent identifiers must be unique; duplicated: ",
         paste(utils::head(unique(ids[duplicated(ids)]), 5L), collapse = ", "),
         ".", call. = FALSE)
  }

  ## ---- Ratings as a numeric matrix ---------------------------------------
  values <- lapply(ratings, function(col) as_rating(data[[col]], col))
  Y <- matrix(unlist(values), nrow = nrow(data),
              dimnames = list(NULL, ratings))
  if (!is.null(scale)) {
    out_of <- !is.na(Y) & (Y < scale[1L] | Y > scale[2L])
    if (any(out_of)) {
      bad <- which(out_of, arr.ind = TRUE)[1L, ]
      stop(sum(out_of), " rating(s) fall outside `scale` = [", scale[1L],
           ", ", scale[2L], "], for example ", fmt(Y[bad[1L], bad[2L]]),
           " in column '", ratings[bad[2L]], "'.", call. = FALSE)
    }
  }

  ## ---- Which vignette each rating column refers to ------------------------
  body <- as.data.frame(design)
  k <- length(ratings)
  if (inherits(design, "fs_assignment") || "respondent" %in% names(body)) {
    lookup <- responses_from_schedule(body, ids, k, by)
  } else {
    lookup <- responses_from_design(body, data, ids, k, by, block)
  }

  ## ---- Assemble the long data ---------------------------------------------
  respondent_rows <- match(lookup$respondent, ids)
  covars <- setdiff(names(data), c(ratings, block))
  covars <- setdiff(covars, id)
  attr_cols <- setdiff(names(lookup),
                       c("respondent", "block", "position", "vignette",
                         ".column"))
  clash <- intersect(covars, c(attr_cols, name, "respondent", "block",
                               "position", "vignette"))
  if (length(clash) > 0L) {
    stop("Column(s) of `data` have the same name as a column of the ",
         "result: ", paste(clash, collapse = ", "), ". Rename them first.",
         call. = FALSE)
  }

  out <- lookup[, c("respondent", "block", "position", "vignette", attr_cols),
                drop = FALSE]
  out[[name]] <- Y[cbind(respondent_rows, lookup$.column)]
  for (v in covars) {
    out[[v]] <- data[[v]][respondent_rows]
  }

  factors <- attr(design, "factors")
  for (v in attr_cols) {
    if (is.character(out[[v]])) {
      lv <- if (!is.null(factors[[v]])) {
        unique(as.character(factors[[v]]))
      } else {
        unique(out[[v]])
      }
      out[[v]] <- factor(out[[v]], levels = lv)
    }
  }

  missing_by_resp <- tapply(is.na(out[[name]]), out$respondent, sum)
  n_missing <- sum(missing_by_resp)
  if (na == "drop" && n_missing > 0L) {
    out <- out[!is.na(out[[name]]), , drop = FALSE]
    message("Dropped ", n_missing, " missing rating(s) from ",
            sum(missing_by_resp > 0L), " respondent(s).")
  }
  out <- out[order(match(out$respondent, ids), out$position, out$vignette),
             , drop = FALSE]
  rownames(out) <- NULL

  attr(out, "factors") <- factors
  attr(out, "fs_id") <- "respondent"
  attr(out, "fs_scale") <- scale
  attr(out, "fs_response") <- name
  attr(out, "fs_missing") <- data.frame(
    respondent = ids,
    n_missing  = as.integer(missing_by_resp[as.character(ids)]),
    stringsAsFactors = FALSE
  )
  class(out) <- c("fs_responses", "data.frame")
  out
}


#' Convert one rating column to numbers, with a helpful error
#' @noRd
as_rating <- function(x, col) {
  if (is.logical(x)) {
    return(as.numeric(x))
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.character(x)) {
    x[trimws(x) == ""] <- NA_character_
    num <- suppressWarnings(as.numeric(x))
    bad <- !is.na(x) & is.na(num)
    if (any(bad)) {
      stop("Column '", col, "' contains values that are not numbers, such ",
           "as \"", x[bad][1L], "\". Export the ratings as numeric values ",
           "rather than as answer labels.", call. = FALSE)
    }
    return(num)
  }
  if (!is.numeric(x)) {
    stop("Column '", col, "' must be numeric.", call. = FALSE)
  }
  as.numeric(x)
}


#' Map rating columns to schedule rows
#' @noRd
responses_from_schedule <- function(body, ids, k, by) {
  need <- c("respondent", "block", "position", "vignette")
  if (!all(need %in% names(body))) {
    stop("A schedule must have columns ", paste(need, collapse = ", "),
         "; use fs_assign() to make one.", call. = FALSE)
  }
  unknown <- setdiff(as.character(ids), as.character(body$respondent))
  if (length(unknown) > 0L) {
    stop(length(unknown), " respondent id(s) in `data` are not in the ",
         "schedule, for example ", unknown[1L], ". With a schedule, `id` must ",
         "hold the respondent numbers of fs_assign().", call. = FALSE)
  }
  sched <- body[as.character(body$respondent) %in% as.character(ids), ,
                drop = FALSE]
  sizes <- table(sched$respondent)
  if (any(sizes != k)) {
    stop("Each respondent saw ", paste(unique(sizes), collapse = " or "),
         " vignettes in the schedule, but `ratings` has ", k, " columns.",
         call. = FALSE)
  }
  if (by == "position") {
    sched$.column <- sched$position
  } else {
    ## The j-th vignette of the block, in design order.
    rank_in_block <- stats::ave(sched$vignette,
                                sched$respondent,
                                FUN = function(v) rank(v, ties.method = "first"))
    sched$.column <- as.integer(rank_in_block)
  }
  sched$respondent <- ids[match(as.character(sched$respondent),
                                as.character(ids))]
  sched
}


#' Map rating columns to design rows when the platform allocated blocks
#' @noRd
responses_from_design <- function(body, data, ids, k, by, block) {
  if (!"block" %in% names(body)) {
    body$block <- 1L
  }
  body$vignette <- seq_len(nrow(body))
  blocks <- unique(body$block)
  if (length(blocks) > 1L) {
    if (is.null(block)) {
      stop("The design has ", length(blocks), " blocks; name the column of ",
           "`data` that records each respondent's block with `block`.",
           call. = FALSE)
    }
    if (!is.character(block) || length(block) != 1L ||
        !block %in% names(data)) {
      stop("`block` must name a column of `data`.", call. = FALSE)
    }
    resp_block <- data[[block]]
    if (anyNA(resp_block) || !all(resp_block %in% blocks)) {
      stop("The block column must hold block numbers of the design (",
           paste(blocks, collapse = ", "), ").", call. = FALSE)
    }
  } else {
    resp_block <- rep(blocks, nrow(data))
  }
  size <- table(body$block)
  if (any(size != k)) {
    stop("Blocks in the design have ", paste(unique(size), collapse = " or "),
         " vignettes, but `ratings` has ", k, " columns.", call. = FALSE)
  }
  rows <- lapply(seq_along(ids), function(i) {
    part <- body[body$block == resp_block[[i]], , drop = FALSE]
    part$.column <- seq_len(k)
    part$position <- if (by == "position") seq_len(k) else NA_integer_
    part$respondent <- rep(ids[i], k)
    part
  })
  do.call(rbind, rows)
}


#' @title Print survey responses in long format
#'
#' @param x An object of class `fs_responses`, from [fs_responses()].
#' @param n The number of rows to show.
#' @param ... Ignored.
#'
#' @return `x`, invisibly. Called for the side effect of printing.
#' @export
#' @examples
#' design <- fs_defficient(list(a = c("x", "y"), b = 1:2), n_vignettes = 4,
#'                         seed = 1, verbose = FALSE)
#' raw <- data.frame(r1 = c(5, 6), r2 = c(3, 4), r3 = c(7, 8), r4 = c(2, 9))
#' print(fs_responses(raw, design, ratings = c("r1", "r2", "r3", "r4")))
print.fs_responses <- function(x, n = 10L, ...) {
  body <- as.data.frame(x)
  name <- fs_attr(x, "response")
  if (is.null(name) || !all(c("respondent", name) %in% names(body))) {
    print(body)
    return(invisible(x))
  }
  miss <- fs_attr(x, "missing")
  cat("Factorial survey responses\n")
  cat("  Respondents :", length(unique(body$respondent)), "\n")
  cat("  Rows        :", nrow(body), "\n")
  cat("  Response    :", name,
      if (!is.null(fs_attr(x, "scale"))) {
        paste0("(scale ", fs_attr(x, "scale")[1L], " to ",
               fs_attr(x, "scale")[2L], ")")
      } else "", "\n")
  if (!is.null(miss) && sum(miss$n_missing) > 0L) {
    cat("  Missing     :", sum(miss$n_missing), "rating(s) from",
        sum(miss$n_missing > 0L), "respondent(s)\n")
  }
  cat("\n")
  n <- min(n, nrow(body))
  print(utils::head(body, n))
  if (nrow(body) > n) {
    cat("... ", nrow(body) - n, " more row(s)\n", sep = "")
  }
  invisible(x)
}


#' @title Screen survey responses for low-quality answers
#'
#' @description
#' Summarises each respondent's answers and flags patterns that often signal
#' inattentive responding: giving the same rating to every vignette
#' (straight-lining), leaving ratings unanswered, and, when completion times
#' are available, finishing implausibly fast. The function only reports; it
#' does not remove anyone. Whether flagged respondents should be excluded is a
#' judgement to make, and to report, before looking at the results.
#'
#' @param x Responses in long format, usually from [fs_responses()].
#' @param response The name of the response column. Taken from `x` when it
#'   comes from [fs_responses()].
#' @param id The name of the respondent column. Taken from `x` when it comes
#'   from [fs_responses()].
#' @param duration Optionally, the name of a column holding each respondent's
#'   completion time (any unit).
#' @param min_duration The completion time below which a respondent is
#'   flagged as a speeder. If `NULL` (the default) and `duration` is given,
#'   one third of the median completion time is used, a common rule of thumb.
#'
#' @return An object of class `fs_response_check`, a data frame with one row
#'   per respondent and columns `respondent`, `n_rated`, `n_missing`,
#'   `mean`, `sd`, `n_distinct` (the number of distinct ratings given),
#'   `modal_share` (the share of ratings equal to the most frequent one),
#'   `straightline` (every rating identical), `incomplete` (at least one
#'   rating missing) and, with `duration`, `duration` and `speeder`.
#'
#' @seealso [fs_responses()]
#'
#' @export
#' @examples
#' design <- fs_defficient(list(a = c("x", "y"), b = 1:2), n_vignettes = 4,
#'                         seed = 1, verbose = FALSE)
#' raw <- data.frame(minutes = c(6, 1, 7),
#'                   r1 = c(5, 5, 8), r2 = c(3, 5, 6),
#'                   r3 = c(7, 5, NA), r4 = c(2, 5, 9))
#' resp <- fs_responses(raw, design, ratings = c("r1", "r2", "r3", "r4"))
#' fs_check_responses(resp, duration = "minutes")
fs_check_responses <- function(x,
                               response = NULL,
                               id = NULL,
                               duration = NULL,
                               min_duration = NULL) {
  if (!is.data.frame(x)) {
    stop("`x` must be a data frame of responses in long format.",
         call. = FALSE)
  }
  if (is.null(response)) response <- fs_attr(x, "response")
  if (is.null(id)) id <- fs_attr(x, "id")
  if (is.null(response) || is.null(id)) {
    stop("Give `response` and `id`, or use responses from fs_responses().",
         call. = FALSE)
  }
  for (v in c(response, id, duration)) {
    if (!v %in% names(x)) {
      stop("Column '", v, "' not found in `x`.", call. = FALSE)
    }
  }
  y <- x[[response]]
  if (!is.numeric(y)) {
    stop("The response column must be numeric.", call. = FALSE)
  }
  ids <- unique(x[[id]])
  groups <- split(y, factor(x[[id]], levels = ids))

  stat <- function(f) unname(vapply(groups, f, numeric(1L)))
  n_rated <- stat(function(v) sum(!is.na(v)))
  sds <- stat(function(v) if (sum(!is.na(v)) > 1L) stats::sd(v, na.rm = TRUE)
              else NA_real_)
  n_distinct <- stat(function(v) length(unique(v[!is.na(v)])))
  modal <- stat(function(v) {
    v <- v[!is.na(v)]
    if (length(v) == 0L) NA_real_ else max(table(v)) / length(v)
  })
  means <- stat(function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE))

  in_rows <- stat(function(v) sum(is.na(v)))
  miss <- fs_attr(x, "missing")
  n_missing <- if (!is.null(miss) && identical(id, fs_attr(x, "id"))) {
    dropped <- miss$n_missing[match(as.character(ids),
                                    as.character(miss$respondent))]
    ifelse(is.na(dropped), in_rows, pmax(dropped, in_rows))
  } else {
    in_rows
  }

  out <- data.frame(
    respondent   = ids,
    n_rated      = as.integer(n_rated),
    n_missing    = as.integer(n_missing),
    mean         = means,
    sd           = sds,
    n_distinct   = as.integer(n_distinct),
    modal_share  = modal,
    straightline = n_rated > 1L & n_distinct == 1L,
    incomplete   = n_missing > 0L,
    stringsAsFactors = FALSE
  )
  threshold <- NULL
  if (!is.null(duration)) {
    d <- x[[duration]]
    if (!is.numeric(d)) {
      stop("The duration column must be numeric.", call. = FALSE)
    }
    dur <- unname(vapply(split(d, factor(x[[id]], levels = ids)),
                         function(v) v[1L], numeric(1L)))
    threshold <- if (is.null(min_duration)) {
      stats::median(dur, na.rm = TRUE) / 3
    } else {
      if (!is.numeric(min_duration) || length(min_duration) != 1L ||
          is.na(min_duration)) {
        stop("`min_duration` must be a single number.", call. = FALSE)
      }
      min_duration
    }
    out$duration <- dur
    out$speeder <- !is.na(dur) & dur < threshold
  }
  attr(out, "min_duration") <- threshold
  class(out) <- c("fs_response_check", "data.frame")
  out
}


#' @title Print a response screening summary
#'
#' @param x An object of class `fs_response_check`, from
#'   [fs_check_responses()].
#' @param ... Ignored.
#'
#' @return `x`, invisibly. Called for the side effect of printing.
#' @export
#' @examples
#' design <- fs_defficient(list(a = c("x", "y"), b = 1:2), n_vignettes = 4,
#'                         seed = 1, verbose = FALSE)
#' raw <- data.frame(r1 = c(5, 5), r2 = c(3, 5), r3 = c(7, 5), r4 = c(2, 5))
#' print(fs_check_responses(fs_responses(raw, design,
#'                                       ratings = c("r1", "r2", "r3", "r4"))))
print.fs_response_check <- function(x, ...) {
  body <- as.data.frame(x)
  if (!all(c("straightline", "incomplete") %in% names(body))) {
    print(body)
    return(invisible(x))
  }
  n <- nrow(body)
  pct <- function(k) paste0(k, " (", formatC(100 * k / n, format = "f",
                                             digits = 1), "%)")
  cat("Response screening\n")
  cat("  Respondents     :", n, "\n")
  cat("  Straight-lining :", pct(sum(body$straightline)), "\n")
  cat("  Incomplete      :", pct(sum(body$incomplete)), "\n")
  if ("speeder" %in% names(body)) {
    cat("  Speeders        :", pct(sum(body$speeder)),
        paste0("(faster than ", fmt(attr(x, "min_duration")), ")"), "\n")
  }
  flags <- body$straightline | body$incomplete
  if ("speeder" %in% names(body)) flags <- flags | body$speeder
  cat("  Any flag        :", pct(sum(flags)), "\n")
  cat("\nFlags are for inspection; no respondent has been removed.\n")
  if (any(flags)) {
    cat("\nFlagged respondents:\n")
    print(utils::head(body[flags, , drop = FALSE], 10L), row.names = FALSE)
    if (sum(flags) > 10L) {
      cat("... ", sum(flags) - 10L, " more\n", sep = "")
    }
  }
  invisible(x)
}
