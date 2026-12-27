#' @noRd
now_time <- function() {
  as.POSIXct(Sys.time(), tz = Sys.timezone())
}
#' @noRd
process_df_list <- function(list,
                            drop_empty = TRUE,
                            silent = FALSE) {
  if (is_something(list)) {
    if (!is_df_list(list))
      cli_abort("list must be ...... a list :)")
    if (drop_empty) {
      is_a_df_with_rows <- list |>
        lapply(function(x) {
          is_df <- is.data.frame(x)
          out <- FALSE
          if (is_df) {
            out <- nrow(x) > 0L
          }
          out
        }) |>
        unlist()
      keeps <- which(is_a_df_with_rows)
      drops <- which(!is_a_df_with_rows)
      if (length(drops) > 0L) {
        if (!silent) {
          msg <- "Dropping non-data.frames and empties: {toString(names(drops)}"
          cli_alert_info(msg)
        }
      }
      list <- list[keeps]
    }
    if (length(list) > 0L) {
      if (!is_named_df_list(list)) {
        names(list) <- paste0(seq_along(list))
      }
    }
  }
  list
}
#' @noRd
is_something <- function(thing, row_length = 0L) {
  if (is.null(thing)) {
    return(FALSE)
  }
  if (is.data.frame(thing)) {
    return(nrow(thing) > row_length)
  }
  the_length <- length(thing)
  if (the_length == 0L) {
    return(FALSE)
  }
  if (the_length > 1L || is.list(thing) || is.function(thing)) {
    return(TRUE)
  }
  if (is.na(thing)) {
    return(FALSE)
  }
  if (is.character(thing)) {
    return(nzchar(thing))
  }
  TRUE
}
#' @noRd
sanitize_path <- function(path) {
  sanitized <- gsub("\\\\", "/", path)
  sanitized <- normalizePath(sanitized, winslash = "/", mustWork = FALSE)
  sanitized
}
#' @noRd
all_character_cols <- function(form) {
  as.data.frame(lapply(form, as.character))
}
#' @noRd
all_character_cols_list <- function(list) {
  lapply(list, all_character_cols)
}
#' @noRd
vec1_in_vec2 <- function(vec1, vec2) {
  vec1[which(vec1 %in% vec2)]
}
#' @noRd
vec1_not_in_vec2 <- function(vec1, vec2) {
  vec1[which(!vec1 %in% vec2)]
}
#' @noRd
length_unique <- function(x) {
  length(unique(x))
}
#' @noRd
drop_nas <- function(x) {
  if (length(x) == 0L) {
    return(x)
  }
  x[!unlist(lapply(x, is.na))]
}
#' @noRd
is_named_df_list <- function(x, strict = FALSE) {
  is_named_list(x) && is_df_list(x, strict = strict)
}
#' @noRd
is_named_list <- function(x, recursive = FALSE) {
  if (!is.list(x)) {
    return(FALSE)
  }
  if (is.null(names(x))) {
    return(FALSE)
  }
  named_all <- TRUE
  if (recursive) {
    for (n in names(x)) {
      element <- x[[n]]
      if (is.list(element)) {
        named_all <- named_all && is_named_list(element)
      }
    }
  }
  named_all
}
#' @noRd
trim_string <- function(string, max_length) {
  substr(string, 1L, max_length)
}
#' @noRd
unique_trimmed_strings <- function(strings, max_length) {
  trimmed_strings <- lapply(strings, trim_string, max_length = max_length) |>
    unlist()
  # Initialize a vector to store unique strings
  unique_strings <- character(length(trimmed_strings))
  # Initialize a counter to keep track of occurrences
  counts <- integer(length(trimmed_strings))
  for (i in seq_along(trimmed_strings)) {
    base_string <- trimmed_strings[i]
    new_string <- base_string
    counter <- 1L
    # Keep adjusting the string until it's unique
    while (new_string %in% unique_strings) {
      new_string <- paste0(
        str_trunc(
          base_string,
          width = max_length - str_length(counter),
          side = "right",
          ellipsis = ""
        ),
        counter
      )
      counter <- counter + 1L
    }
    unique_strings[i] <- new_string
    counts[i] <- counter
  }
  unique_strings
}
#' @noRd
which_duplicated <- function(x) {
  which(duplicated(x))
}
#' @noRd
is_consecutive_srt_1 <- function(vec) {
  if (vec[1L] != 1L) {
    return(FALSE)
  }
  if (length(vec) > 1L) {
    for (i in 2L:length(vec)) {
      if (vec[i] != vec[i - 1L] + 1L) {
        return(FALSE)
      }
    }
  }
  TRUE
}
#' @noRd
remove_html_tags <- function(text_vector) {
  html_pattern <- "<[^>]+>"
  cleaned_vector <- gsub(html_pattern, "", text_vector)
  cleaned_vector
}
#' @noRd
object_size <- function(x) {
  format(object.size(x), units = "auto")
}
#' @noRd
drop_if <- function(x, drops) {
  x[which(!x %in% drops)]
}
#' @noRd
clean_env_names <- function(env_names,
                            silent = FALSE,
                            lowercase = TRUE) {
  if (length(env_names) == 0L || is.null(env_names)) {
    return(character(0L))
  }
  cleaned_names <- character(length(env_names))
  if (lowercase) {
    env_names <- tolower(env_names)
  }
  for (i in seq_along(env_names)) {
    cleaned_name <- env_names[i]
    is_valid <- is_env_name(cleaned_name, silent = TRUE)
    if (!is_valid) {
      if (!silent) {
        message("Invalid environment name: '", cleaned_name)
      }
      cleaned_name <- trimws(gsub("[^A-Za-z0-9_]", " ", cleaned_name))
      cleaned_name <- gsub("__", "_", gsub(" ", "_", cleaned_name))
      is_valid <- is_env_name(cleaned_name, silent = TRUE)
      if (!is_valid) {
        cli_abort(paste0("Unable to convert name: ", cleaned_name))
      }
    }
    cleaned_names[i] <- cleaned_name
  }
  cleaned_names <- make_unique(cleaned_names)
  cleaned_names
}
#' @noRd
make_unique <- function(x) {
  n <- ave(x, x, FUN = seq_along)
  ifelse(duplicated(x) | duplicated(x, fromLast = TRUE),
         paste0(x, "_", n),
         x)
}
#' @noRd
is_df_list <- function(x, strict = FALSE) {
  if (!is.list(x)) {
    return(FALSE)
  }
  if (length(x) == 0L) {
    return(FALSE)
  }
  if (is_nested_list(x)) {
    return(FALSE)
  }
  out <- unlist(lapply(x, is.data.frame))
  if (strict) {
    return(all(out))
  }
  any(out)
}
#' @noRd
check_match <- function(vec_list) {
  sorted_vecs <- lapply(vec_list, sort)
  all(unlist(lapply(sorted_vecs[-1L], function(x) {
    identical(sorted_vecs[[1L]], x)
  })))
}
#' @noRd
is_env_name <- function(env_name, silent = FALSE) {
  result <- tryCatch({
    if (is.null(env_name)) {
      cli_abort("env_name is NULL")
    }
    if (is.na(env_name)) {
      cli_abort("env_name is NA")
    }
    if (!nzchar(env_name)) {
      cli_abort("Short name cannot be empty.")
    }
    if (grepl("^\\d", env_name)) {
      cli_abort("Short name cannot start with a number.")
    }
    if (grepl("[^A-Za-z0-9_]", env_name)) {
      cli_abort("Short name can only have letters, numbers, and underscores.")
    }
    return(TRUE)
  }, error = function(e) {
    if (!silent) {
      cli_alert_danger(e$message)
    }
    FALSE
  })
  result
}
#' @noRd
is_nested_list <- function(x) {
  if (!is.list(x)) {
    return(FALSE)
  }
  if (is.data.frame(x)) {
    return(FALSE)
  }
  outcome <- length(x) == 0L
  for (i in seq_along(x)) {
    outcome <- outcome || is_nested_list(x[[i]])
  }
  outcome
}
#' @noRd
add_redcap_links <- function(form, project) {
  # add instance links
  if (project$metadata$id_col %in% colnames(form)) {
    rows_x <- which(
      project$metadata$raw_structure_cols %in% colnames(form) &
        project$metadata$raw_structure_cols != project$metadata$id_col
    )
    form_structure_cols <- project$metadata$raw_structure_cols[rows_x]
    link_head <- project$links$redcap_record_home
    link_tail <- paste0("&id=", form[[project$metadata$id_col]])
    if ("redcap_repeat_instrument" %in% form_structure_cols) {
      link_head <- project$links$redcap_record_subpage
      link_tail <-
        paste0(link_tail, "&page=", form[["redcap_repeat_instrument"]])
    }
    if ("redcap_repeat_instance" %in% form_structure_cols) {
      link_head <- project$links$redcap_record_subpage
      link_tail <-
        paste0(link_tail, "&instance=", form[["redcap_repeat_instance"]])
    }
    form[[REDCAPSYNC_LINK_NAME]] <- paste0(link_head, link_tail)
    if ("arm_number" %in% colnames(form)) {
      form[[REDCAPSYNC_LINK_NAME]] <-
        paste0(form[[REDCAPSYNC_LINK_NAME]], "&arm=", form[["arm_number"]])
    }
  }
  form
}
#' @noRd
split_choices <- function(x) {
  result <- x
  # added this to account for redcap metadata output if not a number
  result <- gsub("\n", " | ", result)
  result <- result |>
    strsplit("[|]") |>
    unlist()
  if (any(!grepl(",", result))) {
    cli_abort("split choice error: {x}")
  }
  result <- result |> str_split_fixed(",", 2L)
  check_length <- length(result[, 1L])
  choices_data <- data.frame(
    code = trimws(result[, 1L]),
    name = trimws(result[, 2L]), # is this risky? to trim ws if otherwise unique
    stringsAsFactors = FALSE
  )
  rownames(choices_data) <- NULL
  if (anyNA(choices_data$code)) {
    cli_abort("split choice error: {x}")
  }
  if (anyNA(choices_data$name)) {
    cli_abort("split choice error: {x}")
  }
  if (nrow(choices_data) != check_length) {
    cli_abort("split choice error: {x}")
  }
  # if (!all(nzchar(choices_data$name))) {
  #   cli_abort("split choice error: {x}")
  # } # allow ""
  choices_data
}
#' @noRd
get_match <- function(x, return_field, match_field, match_text) {
  x[[return_field]][which(x[[match_field]] %in% match_text)]
}
#' @noRd
file_ext_alias <- function(x) {
  pos <- regexpr("\\.([[:alnum:]]+)$", x)
  ifelse(pos > -1L, substring(x, pos + 1L), "")
}
#' @noRd
try_else_null <- function(expr) {
  tryCatch(
    expr = expr,
    error = function(e) {
      NULL
    }
  )
}
#' @noRd
na_if_null <- function(x) {
  ifelse(is.null(x), NA, x)
}
#' @noRd
null_if_na <- function(x) {
  if (is.na(x)) {
    return(NULL)
  }
  x
}
#' @noRd
quotes_if_na <- function(x) {
  ifelse(is.na(x), "", x)
}
#' @title generate_redcap_ids
#' @description
#' `r lifecycle::badge("experimental")`
#' generate redcap record ids
#' @param project REDCapSync project object
#' @param needed_n integer length of new IDs needed
#' @param random T/F for random
#' @param prefix character string of ID prefix such as "ID" for "ID001"
#' @param chosen_length integer length of padding for IDs
#' @param start_n integer 0 or 1
#' @return character string of new REDCap IDs not included in current object
#' @keywords internal
generate_redcap_ids <- function(project,
                                needed_n,
                                random = TRUE,
                                prefix = "",
                                chosen_length = 6L,
                                start_n = 1L) {
  project <- assert_setup_project(project)
  assert_logical(random)
  assert_integerish(chosen_length, lower = 1L)
  assert_integerish(needed_n, lower = 1L)
  assert_integerish(start_n, lower = 1L)
  used <- project$record_summary[[project$metadata$id_col]]
  chosen_max <- as.integer(paste(rep(9L, chosen_length), collapse = ""))
  all <- paste0(prefix,
                sprintf(paste0("%0", chosen_length, "d"), start_n:chosen_max))
  unused <- all[which(!all %in% used)]
  if (random) {
    new_records <- sample(unused, needed_n, replace = FALSE)
  } else {
    new_records <- unused[1L:needed_n]
  }
  new_records
}
