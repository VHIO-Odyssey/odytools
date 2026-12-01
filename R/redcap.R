# Helper function to extract content in import_rc
extract_data <- function(content, token, url) {
  result <- httr::POST(
    url,
    body = list(
      "token" = token,
      content = content,
      format = "csv",
      returnFormat = "csv"
    ),
    encode = "form"
  ) |>
    httr::content(show_col_types = FALSE) |>
    suppressWarnings()

  attr(result, "is_available") <- stringr::str_detect(
    names(result)[1],
    "^ERROR",
    negate = TRUE
  )

  result
}


# Helper function to import a REDCap project
import_rc <- function(
  token = NULL,
  form = NULL,
  url = "https://redcap.vhio.net/redcap/api/"
) {
  # Data import
  import_date <- Sys.time()

  metadata <- extract_data("metadata", token, url)

  if (is.null(form)) {
    formData <- list(
      "token" = token,
      content = "record",
      action = "export",
      format = "csv",
      type = "flat",
      csvDelimiter = "",
      rawOrLabel = "raw",
      rawOrLabelHeaders = "raw",
      exportCheckboxLabel = "false",
      exportSurveyFields = "false",
      exportDataAccessGroups = "true",
      returnFormat = "json"
    )
  } else {
    id_var <- metadata[[1]][1]

    formData <- list(
      "token" = token,
      content = "record",
      action = "export",
      format = "csv",
      type = "flat",
      csvDelimiter = "",
      rawOrLabel = "raw",
      rawOrLabelHeaders = "raw",
      "fields[0]" = id_var,
      "forms[0]" = form,
      exportCheckboxLabel = "false",
      exportSurveyFields = "false",
      exportDataAccessGroups = "true",
      returnFormat = "json"
    )
  }

  redcap_data <- httr::POST(url, body = formData, encode = "form") |>
    httr::content(
      na = "",
      col_types = readr::cols(.default = readr::col_character())
    )

  if (!is.data.frame(redcap_data)) {
    stop(redcap_data)
  }

  # Metadata imports
  project_info <- extract_data("project", token, url)
  forms <- extract_data("instrument", token, url)
  events <- extract_data("event", token, url)
  forms_event_mapping <- extract_data("formEventMapping", token, url)
  # repeating <- extract_data("repeatingFormsEvents", token, url)
  #! repeatingFormsEvents ya no es importable.
  #  Se requieren privilegios adicionales a los estandar de la API. Se arregla
  #  deduciendo el patrón de repetición a partir del propio data frame de datos.
  repeating_info_vars <-
    redcap_data |>
    dplyr::select(
      tidyselect::any_of(c(
        "redcap_event_name",
        "redcap_repeat_instrument",
        "redcap_repeat_instance"
      ))
    )
  if (ncol(repeating_info_vars) == 0) {
    repeating <- NULL
  } else {
    repeating <-
      repeating_info_vars |>
      dplyr::filter(!is.na(.data[["redcap_repeat_instance"]])) |>
      dplyr::select(
        tidyselect::any_of(c(
          event_name = "redcap_event_name",
          form_name = "redcap_repeat_instrument"
        ))
      ) |>
      unique()
  }
  arms <- extract_data("arm", token, url)
  has_dag <- any(names(redcap_data) == "redcap_data_access_group")
  if (has_dag) {
    #! dag ya no es importable.
    # Al menos conprivilegios estandar.
    # Intento sacar la info de redcap_data directamente.
    # dag <- extract_data("dag", token, url)
    subjects_dag <- redcap_data |>
      dplyr::select(1, "redcap_data_access_group") |>
      unique() |>
      # In very rare cases a subject can be present but with absolutly no data,
      # even with no dag info. It is removed to avoid a NA row in the final dag
      # table.
      na.omit()
    dag_labels <- get_dag(
      token,
      colnames(redcap_data)[1],
      url
    ) |>
      dplyr::select(
        colnames(redcap_data)[1],
        "redcap_data_access_group"
      ) |>
      unique() |>
      dplyr::mutate(
        dplyr::across(tidyselect::everything(), as.character)
      ) |>
      # In very rare cases a subject can be present but with absolutly no data,
      # even with no dag info. It is removed to avoid a NA row in the final dag
      # table.
      na.omit()

    dag <-
      dplyr::left_join(
        subjects_dag,
        dag_labels,
        by = colnames(redcap_data)[1]
      ) |>
      dplyr::select(
        data_access_group_name = "redcap_data_access_group.y",
        unique_group_name = "redcap_data_access_group.x"
      ) |>
      unique()

    redcap_data <- redcap_data |>
      dplyr::select(-"redcap_data_access_group")
  }

  # Indentifying variable
  id_var <- colnames(redcap_data)[1]

  # Project-level missing codes
  missing_codes_v0 <- project_info$missing_data_codes |>
    stringr::str_split("\\|", simplify = TRUE) |>
    stringr::str_trim() |>
    stringr::str_split_fixed(",", n = 2)

  missing_codes <- tibble::tibble(
    raw_value = missing_codes_v0[, 1],
    label = stringr::str_trim(missing_codes_v0[, 2])
  ) |>
    dplyr::mutate(
      raw_value = tidyr::replace_na(
        .data[["raw_value"]],
        "No missing codes in this project."
      )
    )

  # MedDRA fields (if present) and their codes
  meddra_fields <- metadata |>
    dplyr::filter(
      .data[["select_choices_or_calculations"]] == "BIOPORTAL:MEDDRA"
    ) |>
    dplyr::pull("field_name")

  if (length(meddra_fields) > 0) {
    meddra_codes <- purrr::map_dfr(
      meddra_fields,
      function(x) {
        tbl <- tibble::tibble(
          code = get_single_field(token, x, "raw", url) |> as.character(),
          label = get_single_field(token, x, "label", url)
        )
        if (nrow(tbl) == 0) {
          return(NULL)
        } else {
          return(tbl)
        }
      }
    ) |>
      unique() |>
      dplyr::arrange("code")
  }

  # ATC fields (if present) and their codes
  atc_fields <- metadata |>
    dplyr::filter(
      .data[["select_choices_or_calculations"]] == "BIOPORTAL:ATC"
    ) |>
    dplyr::pull("field_name")

  if (length(atc_fields) > 0) {
    atc_codes <- purrr::map_dfr(
      atc_fields,
      function(x) {
        tbl <- tibble::tibble(
          code = get_single_field(token, x, "raw", url) |> as.character(),
          label = get_single_field(token, x, "label", url)
        )
        if (nrow(tbl) == 0) {
          return(NULL)
        } else {
          return(tbl)
        }
      }
    ) |>
      unique() |>
      dplyr::arrange("code")
  }

  # Add to metadata complete_info variables to include them when nesting
  complete_vars <- stringr::str_c(forms$instrument_name, "_complete")
  avail_complete_vars <- names(redcap_data)[
    names(redcap_data) %in% complete_vars
  ]
  complete_metadata <- tibble::tibble(
    field_name = avail_complete_vars,
    form_name = stringr::str_remove(avail_complete_vars, "_complete"),
    field_type = "complete_info",
    select_choices_or_calculations = "0, Incomplete | 1, Unverified | 2, Complete"
  )
  metadata <- dplyr::bind_rows(metadata, complete_metadata)

  # attributes
  attr(redcap_data, "project_info") <- project_info
  attr(redcap_data, "metadata") <- metadata
  attr(redcap_data, "forms") <- forms
  if (stringr::str_detect(colnames(events)[1], "ERROR", negate = TRUE)) {
    attr(redcap_data, "events") <- events
  }
  if (
    stringr::str_detect(
      colnames(forms_event_mapping)[1],
      "ERROR",
      negate = TRUE
    )
  ) {
    attr(redcap_data, "forms_events_mapping") <- forms_event_mapping
  }
  # Esta manera de decidir si meter repeating era para cuando se sacaba la info
  # de la API. Lo conservo por si en el futuro se puede usar de nuevo.
  # if (stringr::str_detect(colnames(repeating)[1], "ERROR", negate = TRUE)) {
  #   attr(redcap_data, "repeating") <- repeating
  # }
  attr(redcap_data, "repeating") <- repeating
  if (stringr::str_detect(colnames(arms)[1], "ERROR", negate = TRUE)) {
    attr(redcap_data, "arms") <- arms
  }
  attr(redcap_data, "phantom_variables") <- metadata |>
    dplyr::mutate(
      present = .data[["field_name"]] %in%
        stringr::str_remove(colnames(redcap_data), "___.+$")
    ) |>
    dplyr::filter(!.data[["present"]]) |>
    dplyr::select("field_name", "field_type", "form_name")
  attr(redcap_data, "checkbox_aux") <- names(redcap_data) |>
    stringr::str_subset("___.+$")
  attr(redcap_data, "missing_codes") <- missing_codes
  attr(redcap_data, "id_var") <- id_var
  attr(redcap_data, "subjects") <- redcap_data |>
    dplyr::pull(dplyr::all_of(id_var)) |>
    unique()
  if (has_dag) {
    attr(redcap_data, "dag") <- dag
    attr(redcap_data, "subjects_dag") <- subjects_dag
  }
  if (length(meddra_fields) > 0) {
    attr(redcap_data, "meddra_fields") <- meddra_fields
    attr(redcap_data, "meddra_codes") <- meddra_codes
  }
  if (length(atc_fields) > 0) {
    attr(redcap_data, "atc_fields") <- atc_fields
    attr(redcap_data, "atc_codes") <- atc_codes
  }
  attr(redcap_data, "import_date") <- import_date

  # Delete unnecessary attributes
  attr(redcap_data, "spec") <- NULL
  attr(redcap_data, "problems") <- NULL

  redcap_data
}

# Helper function to get a single field from a RedCap project in a vector
get_single_field <- function(
  token,
  field,
  raw_label,
  url
) {
  formData <- list(
    "token" = token,
    content = "record",
    action = "export",
    format = "csv",
    type = "flat",
    csvDelimiter = "",
    "fields[0]" = field,
    rawOrLabel = raw_label,
    rawOrLabelHeaders = "raw",
    exportCheckboxLabel = "false",
    exportSurveyFields = "false",
    exportDataAccessGroups = "false",
    returnFormat = "json"
  )
  response <- httr::POST(url, body = formData, encode = "form")
  result <- httr::content(response) |>
    suppressMessages()

  result[[1]]
}

# Second helper function to get the data access groups
get_dag <- function(
  token,
  id_var,
  url
) {
  formData <- list(
    "token" = token,
    content = "record",
    action = "export",
    format = "csv",
    type = "flat",
    csvDelimiter = "",
    "fields[0]" = id_var,
    rawOrLabel = "label",
    rawOrLabelHeaders = "raw",
    exportCheckboxLabel = "false",
    exportSurveyFields = "false",
    exportDataAccessGroups = "true",
    returnFormat = "json"
  )
  response <- httr::POST(url, body = formData, encode = "form")
  httr::content(response) |>
    suppressMessages()
}


# Helper function that transform a redcap dictionary into a named vector.
process_raw_dic <- function(raw_dic) {
  codes <- stringr::str_replace_all(
    # trick to allow "|" inside the labels.
    raw_dic,
    "\\|([^,]+,)",
    "[||] \\1"
  ) |>
    stringr::str_split("\\[\\|\\|\\]") |>
    unlist() |>
    # Clave, lo que separa el valor de la etiqueta es la primera coma.
    stringr::str_split(",", n = 2) |>
    purrr::map(
      function(x) {
        x <- stringr::str_trim(x)
        c(
          stringr::str_c("`", x[2], "`"),
          stringr::str_c("'", x[1], "'")
        )
      }
    ) |>
    purrr::map(function(x) stringr::str_c(x, collapse = " = ")) |>
    stringr::str_c(collapse = ", ")
  stringr::str_c("c(", codes, ")") |>
    str2lang() |>
    try(silent = TRUE)
}

# Helper function to label the imported dataframe from import_rc
label_rc_import <- function(rc_import) {
  metadata <- attr(rc_import, "metadata")
  missing_codes <- attr(rc_import, "missing_codes")
  id_var <- attr(rc_import, "id_var")

  cli::cli_alert_info("Labelling variables...")

  # Dictionaries of all labeled variables
  field_dictionaries_v0 <- metadata |>
    dplyr::select("field_name", "select_choices_or_calculations") |>
    dplyr::filter(
      stringr::str_detect(
        .data[["select_choices_or_calculations"]],
        "^[^,]+,[^\\|]+\\|"
      )
    ) |>
    dplyr::mutate(
      dictionary = purrr::map(
        .data[["select_choices_or_calculations"]],
        process_raw_dic
      )
    ) |>
    dplyr::select(-"select_choices_or_calculations") |>
    dplyr::mutate(
      is_call = purrr::map_lgl(.data[["dictionary"]], ~ class(.)[1] == "call")
    )

  # process_raw_dic puede fallar y devolver un try-error. Los casos fallidos
  # se eliminan.
  field_dictionaries <-
    field_dictionaries_v0 |>
    dplyr::filter(.data[["is_call"]]) |>
    dplyr::select(-"is_call")

  # checkbox variables formating
  # All existing variables in the import
  available_vars <- names(rc_import) |>
    stringr::str_remove("___.+$") |>
    unique()

  checkbox_fields <- metadata |>
    dplyr::filter(
      .data[["field_type"]] == "checkbox",
      # Only variables present in the import are processed. This is needed because
      # the current import can contain the full databae or just one form.
      .data[["field_name"]] %in% available_vars,
      # Single choice not labelled checkbox variables are also excluded
      .data[["select_choices_or_calculations"]] != "1,"
    ) |>
    dplyr::pull("field_name")

  for (checkbox_field in checkbox_fields) {
    # cat(stringr::str_c("Processing checkbox variable ", checkbox_field, "\n"))
    # Columns involved in the definition of the selections
    field_cols <- colnames(rc_import) |>
      stringr::str_subset(
        stringr::str_c("^", checkbox_field, "___")
      )

    # Pulled selections (1s are replaced by the code value and 0s by NAs)
    pulled_selections <- rc_import |>
      dplyr::select(
        tidyselect::matches(
          stringr::str_c("^", checkbox_field, "___")
        )
      ) |>
      purrr::map2_dfc(
        field_cols,
        function(x, y) {
          ifelse(x == "1", stringr::str_split(y, "___")[[1]][2], NA)
        }
      ) |>
      apply(1, stringr::str_c, simplify = FALSE)

    # Translated values
    pulled_selections_char <- pulled_selections |>
      purrr::map_chr(
        function(x) {
          if (all(is.na(x))) {
            return(NA)
          }
          missing_selected <- stringr::str_to_lower(
            missing_codes$raw_value
          ) %in%
            x
          if (any(missing_selected)) {
            return(missing_codes$raw_value[missing_selected])
          }
          na.omit(x) |>
            stringr::str_c(collapse = ", ")
        }
      )

    # Checkbox dictionaries update
    raw_dic <- metadata |>
      dplyr::filter(.data[["field_name"]] == checkbox_field) |>
      dplyr::pull("select_choices_or_calculations") |>
      stringr::str_split("\\|") |>
      unlist() |>
      stringr::str_trim() |>
      stringr::str_split(", ", n = 2) |>
      purrr::reduce(rbind)

    # If the checkbox has only ono label raw_dic is a vector and needs to be
    # matrix.
    if (!is.matrix(raw_dic)) {
      raw_dic <- matrix(raw_dic, ncol = 2)
    }

    # Si uno de los valores de una variable de un checkbox tiene un "-", en las
    #  variables auxiliares aparece como un "_".
    #  Por ejemplo, si la variable ttm_qt_drug tiene el valor 5-fu, en la
    #  columna auxiliar correspondiente es ttm_qt_drug___5_fu.
    #  Se cambia en raw_dic para que coincida y al valor 5_fu se le encuentre
    #  la etiqueta correspondiente.
    raw_dic[, 1] <- stringr::str_replace_all(raw_dic[, 1], "-", "_")
    # Si las etiquetas tienen mayúsculas pasa a minúscula en las auxiliares.
    # se pasa a minúscula para asegurar
    raw_dic[, 1] <- stringr::str_to_lower(raw_dic[, 1])
    present_combinations_v0 <- pulled_selections_char |>
      na.omit() |>
      unique()

    present_combinations <- present_combinations_v0[
      stringr::str_detect(present_combinations_v0, ", ")
    ]

    if (length(present_combinations) != 0) {
      present_combinations_label <- purrr::map(
        present_combinations,
        function(x) {
          combination <- stringr::str_split(x, ", ")[[1]]
          purrr::map_chr(
            combination,
            function(x) raw_dic[raw_dic[, 1] == x, 2]
          ) |>
            stringr::str_c(collapse = ", ")
        }
      )
      added_dic <- stringr::str_c(
        "`",
        present_combinations_label,
        "` = '",
        present_combinations,
        "'"
      ) |>
        stringr::str_c(collapse = ", ") |>
        stringr::str_c(")")

      new_dic <- list(
        stringr::str_c(
          "c(",
          stringr::str_c(
            "`",
            raw_dic[, 2],
            "` = '",
            raw_dic[, 1],
            "'",
            collapse = ", "
          ),
          ",",
          added_dic
        ) |>
          str2lang()
      )
      field_dictionaries[
        field_dictionaries$field_name == checkbox_field,
        2
      ][[1]] <- new_dic
    }
    # New variable is added.
    # It's named as the original variable so it will be picked up during
    # nesting.
    rc_import <- rc_import |>
      dplyr::mutate(
        "{checkbox_field}" := pulled_selections_char
      )
  }

  # Labeling
  for (field in metadata$field_name) {
    if (is.null(rc_import[[field]]) | field == id_var) {
      next
    }
    # cat(stringr::str_c("Labelling ", field, "\n"))
    # Variable label
    form <- metadata |>
      dplyr::filter(.data[["field_name"]] == field) |>
      dplyr::pull("form_name")
    type <- metadata |>
      dplyr::filter(.data[["field_name"]] == field) |>
      dplyr::pull("field_type")
    format <- metadata |>
      dplyr::filter(.data[["field_name"]] == field) |>
      dplyr::pull("text_validation_type_or_show_slider_number")
    type_format <- stringr::str_c(na.omit(c(type, format)), collapse = ":")
    rc_import[[field]] <- labelled::labelled(
      rc_import[[field]],
      label = stringr::str_c(
        form,
        stringr::str_c(field, " (", type_format, ")"),
        sep = "/"
      )
    )

    # Values labels
    ## Defined by dictionary
    if (field %in% field_dictionaries$field_name) {
      dic_to_use <- field_dictionaries |>
        dplyr::filter(.data[["field_name"]] == field) |>
        dplyr::pull("dictionary")
      labelled::val_labels(rc_import[[field]]) <- eval(dic_to_use[[1]])
    }

    ## YesNo variables
    is_yes_no <- metadata |>
      dplyr::filter(.data[["field_name"]] == field) |>
      dplyr::pull("field_type") ==
      "yesno"
    if (is_yes_no) {
      labelled::val_labels(rc_import[[field]]) <- c(No = "0", Yes = "1")
    }

    # Missing codes labels
    present_missing_codes_index <- missing_codes$raw_value %in%
      rc_import[[field]]
    if (any(present_missing_codes_index)) {
      present_missing_codes <- missing_codes$raw_value[
        present_missing_codes_index
      ]
      labelled::na_values(rc_import[[field]]) <- present_missing_codes
    }
  }

  # Si hay variables cuyo labeling ha fallado se almacena en el atributo
  # failed_labels
  if (nrow(field_dictionaries_v0) > nrow(field_dictionaries)) {
    failed_vars <- field_dictionaries_v0 |>
      dplyr::filter(!.data[["is_call"]]) |>
      dplyr::select("field_name") |>
      dplyr::pull()

    failed_labels <-
      metadata |>
      dplyr::filter(.data[["field_name"]] %in% failed_vars) |>
      dplyr::select(
        "field_name",
        "form_name",
        "field_type",
        "select_choices_or_calculations"
      )

    attr(rc_import, "failed_labels") <- failed_labels
  }

  rc_import
}


# Helper function used by nest_rc to evaluate labelled::is_regular_na()
# column by column, preserving each column's labelled/na_values attributes.
# Calling is_regular_na() directly on a data frame (or via apply()/as.matrix,
# which coerce row-wise) strips those attributes, making user-defined missing
# codes indistinguishable from actual data and therefore wrongly flagged as
# "empty". Returns a logical matrix with the same dimensions as df.
regular_na_matrix <- function(df) {
  purrr::map_dfc(df, labelled::is_regular_na) |>
    as.matrix()
}

# Helper function to nest the imported project
nest_rc <- function(rc_raw) {
  id_var <- attr(rc_raw, "id_var")
  metadata <- attr(rc_raw, "metadata")
  repeating <- attr(rc_raw, "repeating")

  cli::cli_alert_info("Nesting the project...")

  # Added structure for projects with no repating forms
  if (is.null(repeating)) {
    rc_raw <- rc_raw |>
      dplyr::mutate(
        redcap_event_name = "classic_project",
        redcap_repeat_instrument = NA,
        redcap_repeat_instance = NA,
        redcap_instance_type = "unique",
        redcap_instance_number = NA,
        .after = 1
      )
    repeating <- tibble::tibble(
      event_name = NA,
      form_name = NA
    )
  }

  # If the project has no events, the dummy event "classic_project" is added.
  if (names(rc_raw)[2] != "redcap_event_name") {
    rc_raw <- rc_raw |>
      dplyr::mutate(
        redcap_event_name = "classic_project",
        .after = 1
      )
    repeating <- repeating |>
      dplyr::mutate(
        event_name = "classic_project",
        .before = 1
      )
  }

  rc_raw <- rc_raw |>
    dplyr::mutate(
      redcap_instance_type = dplyr::case_when(
        is.na(.data[["redcap_repeat_instance"]]) ~ "unique",
        is.na(.data[["redcap_repeat_instrument"]]) ~ "event",
        TRUE ~ "form"
      ),
      redcap_instance_number = .data[["redcap_repeat_instance"]]
    )

  redcap_data <- rc_raw |>
    tidyr::nest(data_raw = -"redcap_event_name") |>
    dplyr::mutate(
      repeating_event = .data[["redcap_event_name"]] %in%
        (repeating |>
          dplyr::filter(is.na(.data[["form_name"]])) |>
          dplyr::pull("event_name")),
      .before = "data_raw"
    ) |>
    dplyr::mutate(
      event_data = purrr::map2(
        .data[["data_raw"]],
        .data[["redcap_event_name"]],
        function(event_data, redcap_event_name) {
          purrr::map_dfr(
            unique(metadata$form_name),
            function(form) {
              form_fields <- metadata |>
                dplyr::filter(.data[["form_name"]] == form) |>
                dplyr::pull("field_name")
              # Variables selection
              if (
                event_data |>
                  dplyr::select(dplyr::any_of(form_fields)) |>
                  # id_var is extracted
                  dplyr::select(-dplyr::any_of(id_var)) |>
                  # User-defined missing codes are real, deliberate data and
                  # should not count as "empty" (unlike regular NAs).
                  regular_na_matrix() |>
                  all()
              ) {
                return(
                  tibble::tibble(
                    form_name = NA,
                    repeating_form = NA,
                    form_data = NA
                  )
                )
              }
              raw_result <- event_data |>
                dplyr::select(
                  # These variables are always selected.
                  dplyr::all_of(id_var),
                  "redcap_repeat_instrument",
                  "redcap_instance_type",
                  "redcap_instance_number",
                  # list of variables from the current form.
                  dplyr::any_of(form_fields),
                  # Possible checkbox original variables
                  dplyr::any_of(
                    tidyselect::starts_with(
                      stringr::str_c(form_fields, "___")
                    )
                  )
                ) |>
                dplyr::mutate(
                  dplyr::across(
                    tidyselect::contains("___"),
                    function(x) as.logical(as.numeric(x))
                  )
                )
              # Rows selection
              is_repeating <- form %in%
                (repeating |>
                  dplyr::filter(
                    .data[["event_name"]] == redcap_event_name
                  ) |>
                  dplyr::pull("form_name"))
              if (is_repeating) {
                filtered_result <- raw_result |>
                  dplyr::filter(.data[["redcap_repeat_instrument"]] == form) |>
                  dplyr::select(-"redcap_repeat_instrument")
              } else {
                filtered_result <- raw_result |>
                  dplyr::filter(is.na(.data[["redcap_repeat_instrument"]])) |>
                  dplyr::select(-"redcap_repeat_instrument")
              }
              filtered_result |>
                dplyr::mutate(
                  form_name = form,
                  repeating_form = is_repeating,
                  .after = dplyr::all_of(id_var)
                ) |>
                tidyr::nest(form_data = c(-"form_name", -"repeating_form"))
            }
          ) |>
            dplyr::filter(!is.na(.data[["form_name"]]))
        }
      )
    ) |>
    dplyr::select(-"data_raw")

  # Clean artifacts
  # Need to know the complete variables to exclude them from the empty-form checks.
  complete_vars <- metadata |>
    dplyr::filter(.data[["field_type"]] == "complete_info") |>
    dplyr::pull("field_name")
  redcap_data <- redcap_data |>
    dplyr::mutate(
      cleaned_data = purrr::map(
        .data[["event_data"]],
        function(rc_raw) {
          rc_raw |>
            dplyr::mutate(
              empty_index = purrr::map(
                .data[["form_data"]],
                function(vars) {
                  to_check_vars <-
                    vars |>
                    dplyr::select(
                      -dplyr::any_of(
                        c(
                          id_var,
                          "redcap_instance_type",
                          "redcap_instance_number",
                          complete_vars
                        )
                      ),
                      -tidyselect::where(is.logical)
                    )
                  # If there are no variables to check we check the presence of the
                  # complete var.
                  # This happens in the BoB id_generation form.
                  if (ncol(to_check_vars) == 0) {
                    dplyr::pull(vars, dplyr::any_of(complete_vars)) |>
                      labelled::is_regular_na()
                  } else {
                    # regular_na_matrix() evaluates is_regular_na() column by
                    # column (preserving labelled/na_values attributes) before
                    # reducing row by row, so an instance whose only content
                    # is a user-defined missing code is not treated as empty.
                    regular_na_matrix(to_check_vars) |>
                      apply(1, all)
                  }
                }
              ),
              variables_clean = purrr::map2(
                .data[["form_data"]],
                .data[["empty_index"]],
                function(x, y) dplyr::filter(x, !y)
              )
            ) |>
            dplyr::select("form_name", "repeating_form", "variables_clean") |>
            dplyr::rename(form_data = "variables_clean")
        }
      )
    ) |>
    dplyr::select(-"event_data") |>
    dplyr::rename(
      event_data = "cleaned_data",
      event_name = "redcap_event_name"
    )

  # aAdd redcap_ preffix to reduce coincidence chances with vars names.
  names(redcap_data) <- stringr::str_c("redcap_", names(redcap_data))
  for (i in 1:nrow(redcap_data)) {
    names(redcap_data$redcap_event_data[[i]]) <- stringr::str_c(
      "redcap_",
      names(redcap_data$redcap_event_data[[i]])
    )
  }

  if (nrow(redcap_data) == 1) {
    return(
      redcap_data |>
        dplyr::select("redcap_event_data") |>
        tidyr::unnest(cols = "redcap_event_data")
    )
  } else {
    return(redcap_data)
  }
}

# Helper function to pass the original import attibutes to the nested final
# data base. Also used in ody_rc_view to restore attributes to clasic projects.
restore_attributes <- function(rc_nested, rc_raw) {
  present_attributes <- names(attributes(rc_raw))

  possible_attributes <- c(
    "project_info",
    "metadata",
    "forms",
    "events",
    "forms_events_mapping",
    "repeating",
    "arms",
    "phantom_variables",
    "checkbox_aux",
    "missing_codes",
    "id_var",
    "subjects",
    "subjects_dag",
    "dag",
    "meddra_fields",
    "meddra_codes",
    "atc_fields",
    "atc_codes",
    "failed_labels",
    "import_date"
  )

  needed_attributes <- possible_attributes[
    possible_attributes %in% present_attributes
  ]

  for (attribute in needed_attributes) {
    attr(rc_nested, attribute) <- attr(rc_raw, attribute)
  }

  rc_nested
}


# Helper funcion to clean the form directly from the import
rc_clean_single_form <- function(rc_import, form) {
  fields <- attr(rc_import, "metadata") |>
    dplyr::filter(.data[["form_name"]] == form) |>
    dplyr::pull("field_name")

  id_var <- attr(rc_import, "id_var")

  rows_with_data <- rc_import |>
    dplyr::select(tidyselect::all_of(fields)) |>
    apply(1, function(x) !all(is.na(x)))

  if (any(names(rc_import) == "redcap_repeat_instance")) {
    rc_import[rows_with_data, ] |>
      dplyr::mutate(
        redcap_form_name = form,
        redcap_instance_type = dplyr::case_when(
          is.na(.data[["redcap_repeat_instance"]]) ~ "unique",
          is.na(.data[["redcap_repeat_instrument"]]) ~ "event",
          TRUE ~ "form"
        ),
        redcap_instance_number = .data[["redcap_repeat_instance"]]
      ) |>
      dplyr::select(
        tidyselect::all_of(id_var),
        tidyselect::any_of("redcap_event_name"),
        "redcap_form_name",
        "redcap_instance_type",
        "redcap_instance_number",
        tidyselect::all_of(fields)
      )
  } else {
    rc_import[rows_with_data, ] |>
      dplyr::mutate(
        redcap_form_name = form,
        redcap_instance_type = "unique",
        redcap_instance_number = NA
      ) |>
      dplyr::select(
        tidyselect::all_of(id_var),
        "redcap_form_name",
        "redcap_instance_type",
        "redcap_instance_number",
        tidyselect::all_of(fields)
      )
  }
}


#' Import a RedCap Project
#'
#' @param token Project token. If not provided, a dialog promp will ask for it
#' @param form Form name to import. If NULL, all the forms will be imported.
#' @param url URL of the RedCap server (VHIO server by default).
#' @param label Logical. Should the variables be labelled according to the metadata?
#' @param nest Logical. Should the data be nested?
#'
#' @return A Tibble wiht metadata attributes (nested if nest = TRUE)
#' @export
ody_rc_import <- function(
  token = NULL,
  form = NULL,
  url = "https://redcap.vhio.net/redcap/api/",
  label = TRUE,
  nest = TRUE
) {
  if (is.null(token)) {
    token <- rstudioapi::askForPassword(
      prompt = "Please enter a RedCap token:"
    )
  }

  cat("\n")
  cli::cli_alert_info("Downloading data from REDCap...")
  rc_raw_import <- import_rc(token, form, url)

  if (!label && !nest && is.null(form)) {
    return(rc_raw_import)
  }

  if (label) {
    rc_import <- label_rc_import(rc_raw_import)
  } else {
    rc_import <- rc_raw_import
  }

  if (!is.null(form)) {
    return(rc_clean_single_form(rc_import, form))
  }

  if (nest) {
    rc_import <- nest_rc(rc_import) |>
      restore_attributes(rc_import)
  }

  class(rc_import) <- c("odytools_redcap", class(rc_import))

  attr(rc_import, "odytools_version") <- packageVersion("odytools")

  # Remove any events that are empty

  if (names(rc_import)[1] == "redcap_event_name") {
    no_empty_events_index <-
      purrr::map_lgl(rc_import$redcap_event_data, ~ nrow(.) > 0)
    rc_import[no_empty_events_index, ]
  } else {
    rc_import
  }
}


# Helper to get the names of the forms that actually have data in a nested
# REDCap import.
rc_forms_with_data <- function(rc_data) {
  if (names(rc_data)[1] == "redcap_event_name") {
    purrr::map(rc_data$redcap_event_data, "redcap_form_name") |>
      unlist() |>
      unique()
  } else {
    unique(rc_data$redcap_form_name)
  }
}

# Helper of select_rc_classic/select_rc_long. Builds the 0-row tibble
# returned when a variable cannot be selected because its form has no data
# yet or because it has no column in the import (phantom variable). Column
# types mirror a normal selection so that later full_joins do not fail on
# type mismatches nor lose rows.
empty_rc_selection <- function(rc_data, var_name, checkbox_aux, long) {
  id_var <- attr(rc_data, "id_var")
  subjects <- attr(rc_data, "subjects")

  # The type of redcap_instance_number depends on the import (logical NA in
  # projects without repeating structures, numeric otherwise), so it is
  # taken from any form with data. If no form has data, all selections will
  # be equally empty and consistent.
  form_data_list <- if (long) {
    purrr::map(rc_data$redcap_event_data, "redcap_form_data") |>
      purrr::flatten()
  } else {
    rc_data$redcap_form_data
  }
  instance_number <- if (length(form_data_list) > 0) {
    form_data_list[[1]]$redcap_instance_number[0]
  } else {
    logical(0)
  }

  var_column <- if (var_name %in% checkbox_aux) logical(0) else character(0)

  empty_selection <- tibble::tibble(
    !!id_var := subjects[0],
    redcap_form_name = character(0),
    redcap_instance_type = character(0),
    redcap_instance_number = instance_number,
    !!var_name := var_column
  )

  if (long) {
    empty_selection <- empty_selection |>
      dplyr::mutate(
        redcap_event_name = character(0),
        .before = "redcap_form_name"
      )
  }

  empty_selection
}

# Helper function of ody_rc_select to select variables in a longitudinal
# project.
select_rc_long <- function(rc_data, var_name, metadata, checkbox_aux) {
  if (
    sum(metadata$field_name == var_name) == 0 &&
      sum(checkbox_aux == var_name) == 0
  ) {
    stop(var_name, " does not exist.")
  }

  id_var <- attr(rc_data, "id_var")

  form_name <- metadata$form_name[
    metadata$field_name == stringr::str_remove(var_name, "___.+$")
  ]

  # The form may have no data yet in this import (it was dropped when
  # nesting because all its values were missing).
  if (!form_name %in% rc_forms_with_data(rc_data)) {
    cli::cli_warn(c(
      "{.var {var_name}} belongs to form {.val {form_name}}, which has no data in this import yet.",
      "i" = "Returning an empty tibble."
    ))
    return(empty_rc_selection(rc_data, var_name, checkbox_aux, long = TRUE))
  }

  selected <- rc_data |>
    dplyr::select("redcap_event_name", "redcap_event_data") |>
    tidyr::unnest(cols = "redcap_event_data") |>
    dplyr::filter(.data[["redcap_form_name"]] == form_name) |>
    tidyr::unnest(cols = "redcap_form_data")

  # Phantom variables (e.g. descriptive fields) are defined in the metadata
  # but never have a column in the import.
  if (!var_name %in% names(selected)) {
    cli::cli_warn(c(
      "{.var {var_name}} is defined in the metadata but has no column in the import (e.g. a descriptive field).",
      "i" = "Returning an empty tibble."
    ))
    return(empty_rc_selection(rc_data, var_name, checkbox_aux, long = TRUE))
  }

  selected |>
    dplyr::select(
      dplyr::all_of(id_var),
      "redcap_event_name",
      "redcap_form_name",
      "redcap_instance_type",
      "redcap_instance_number",
      dplyr::all_of(var_name)
    )
}
# Helper function of ody_rc_select to select variables in a classic project
# with no events
select_rc_classic <- function(rc_data, var_name, metadata, checkbox_aux) {
  if (
    sum(metadata$field_name == var_name) == 0 &&
      sum(checkbox_aux == var_name) == 0
  ) {
    stop(var_name, " does not exist.")
  }

  id_var <- attr(rc_data, "id_var")

  form_name <- metadata$form_name[
    metadata$field_name == stringr::str_remove(var_name, "___.+$")
  ]

  # The form may have no data yet in this import (it was dropped when
  # nesting because all its values were missing).
  if (!form_name %in% rc_forms_with_data(rc_data)) {
    cli::cli_warn(c(
      "{.var {var_name}} belongs to form {.val {form_name}}, which has no data in this import yet.",
      "i" = "Returning an empty tibble."
    ))
    return(empty_rc_selection(rc_data, var_name, checkbox_aux, long = FALSE))
  }

  selected <- rc_data |>
    dplyr::filter(.data[["redcap_form_name"]] == form_name) |>
    tidyr::unnest(cols = "redcap_form_data")

  # Phantom variables (e.g. descriptive fields) are defined in the metadata
  # but never have a column in the import.
  if (!var_name %in% names(selected)) {
    cli::cli_warn(c(
      "{.var {var_name}} is defined in the metadata but has no column in the import (e.g. a descriptive field).",
      "i" = "Returning an empty tibble."
    ))
    return(empty_rc_selection(rc_data, var_name, checkbox_aux, long = FALSE))
  }

  selected |>
    dplyr::select(
      dplyr::all_of(id_var),
      "redcap_form_name",
      "redcap_instance_type",
      "redcap_instance_number",
      dplyr::all_of(var_name)
    )
}


#' Simplify a selection by dropping RedCap structure variables (legacy)
#'
#' @description
#' `r lifecycle::badge("superseded")`
#'
#' Remove RedCap structural columns (redcap_event_name, redcap_form_name,
#' redcap_instance_type, redcap_instance_number) from a data frame or list of
#' data frames.
#'
#' @param selected_data A data frame or list of data frames (typically the
#' output of ody_rc_select or ody_rc_select_form).
#' @param join Logical. If TRUE and selected_data is a list of data frames,
#' the simplified data frames will be joined with `dplyr::full_join` by all
#' the common columns.
#'
#' @return A simplified data frame or list of data frames without the specified
#' RedCap structural columns.
#'
#' @details
#' This function decides whether `redcap_instance_number` can be dropped based
#' on the `repeating` attribute attached to the RedCap import. Since REDCap
#' stopped allowing `repeatingFormsEvents` to be exported with standard API
#' privileges, this attribute is now inferred from the imported data itself
#' (which forms/events actually show a non-missing instance number), instead
#' of coming from the project's design metadata. As a consequence, a
#' form/event that is repeatable by design but has no data yet (e.g. an empty
#' "unscheduled" event) can be wrongly treated as non-repeatable, so
#' `redcap_instance_number` may be dropped even though it could reappear as
#' meaningful once that form/event starts collecting data. This makes the
#' output of this function potentially unstable across successive imports of
#' the same project.
#'
#' Use `ody_rc_simplify_selection2()` instead, which relies only on
#' `forms_events_mapping` (stable project design metadata) and, for
#' single-event forms, on directly observing whether the instance number is
#' NA in the already selected data.
#'
#' To help decide whether migrating matters for a given selection, this
#' function internally runs `ody_rc_simplify_selection2()` on the same input
#' and compares, per form, the set of retained columns. A warning is only
#' raised when the two functions disagree, detailing which columns are kept
#' by one function but not the other. This function's own output is always
#' what gets returned, regardless of the comparison; the internal call to
#' `ody_rc_simplify_selection2()` is wrapped in `tryCatch()` so that an
#' unexpected error there never affects this function's behaviour.
#'
#' @export
ody_rc_simplify_selection <- function(
  selected_data,
  join = FALSE
) {
  event_mapping <- attr(selected_data, "forms_events_mapping")
  repeating <- attr(selected_data, "repeating")

  if (is.data.frame(selected_data)) {
    simp_data <- simplify_selection(selected_data, event_mapping, repeating)
    warn_if_differs_from_v2(selected_data, simp_data)
    return(simp_data)
  }

  simp_data <- purrr::map(
    selected_data,
    simplify_selection,
    event_mapping,
    repeating
  )

  warn_if_differs_from_v2(selected_data, simp_data)

  if (join) {
    simp_data <-
      simp_data |>
      purrr::reduce(dplyr::full_join)
  }

  attr(simp_data, "meddra_codes") <- attr(selected_data, "meddra_codes")
  attr(simp_data, "meddra_fields") <- attr(selected_data, "meddra_fields")
  attr(simp_data, "atc_codes") <- attr(selected_data, "atc_codes")
  attr(simp_data, "atc_fields") <- attr(selected_data, "atc_fields")

  simp_data
}

# Helper function of ody_rc_simplify_selection. Internally runs
# ody_rc_simplify_selection2() (with join = FALSE, so the comparison happens
# per form, before any join can change the column set) and compares the set
# of retained columns per form against the legacy result. Only warns, with
# details on what differs, when the two functions disagree; the legacy
# function's own output is always what gets returned regardless of this
# check. The call to the v2 function is wrapped in tryCatch so that an
# unexpected error there never breaks the (stable) legacy behaviour.
warn_if_differs_from_v2 <- function(selected_data, legacy_result) {
  v2_result <- tryCatch(
    ody_rc_simplify_selection2(selected_data, join = FALSE),
    error = function(e) NULL
  )

  if (is.null(v2_result)) {
    return(invisible(NULL))
  }

  if (is.data.frame(legacy_result)) {
    legacy_by_form <- list(selection = legacy_result)
    v2_by_form <- list(selection = v2_result)
  } else {
    legacy_by_form <- legacy_result
    v2_by_form <- v2_result
  }

  common_forms <- intersect(names(legacy_by_form), names(v2_by_form))

  differing_forms <- purrr::keep(
    common_forms,
    function(form) {
      !setequal(names(legacy_by_form[[form]]), names(v2_by_form[[form]]))
    }
  )

  if (length(differing_forms) == 0) {
    return(invisible(NULL))
  }

  purrr::walk(
    differing_forms,
    function(form) {
      only_legacy <- setdiff(
        names(legacy_by_form[[form]]),
        names(v2_by_form[[form]])
      )
      only_v2 <- setdiff(
        names(v2_by_form[[form]]),
        names(legacy_by_form[[form]])
      )

      msg <- c(
        "{.fn ody_rc_simplify_selection} and {.fn ody_rc_simplify_selection2} disagree on form {.val {form}}."
      )
      if (length(only_legacy) > 0) {
        msg <- c(
          msg,
          "i" = "Kept only by the legacy function: {.field {only_legacy}}."
        )
      }
      if (length(only_v2) > 0) {
        msg <- c(
          msg,
          "i" = "Kept only by {.fn ody_rc_simplify_selection2}: {.field {only_v2}}."
        )
      }
      msg <- c(
        msg,
        "i" = "Consider switching to {.fn ody_rc_simplify_selection2}, which is safer against forms/events without data yet."
      )

      cli::cli_alert_warning(msg)
    }
  )

  invisible(NULL)
}

simplify_selection <- function(selected_data, event_mapping, repeating) {
  # Variables location
  ## The form the variables belong to (easy, taken from selected data)
  form_origin <- unique(selected_data$redcap_form_name)
  ## Possible events the form can belong to (from attributes)
  if (!is.null(event_mapping)) {
    possible_events <-
      event_mapping |>
      dplyr::filter(.data$form == form_origin) |>
      dplyr::pull("unique_event_name")
  } else {
    possible_events <- "Classic_project_with_no_events"
  }

  # redcap_form_name and redcap_instance_number are always removed
  removed_redcap_vars <- c("redcap_form_name", "redcap_instance_type")

  # Remove instance only if the form is not repeating in any event
  if (!is.null(repeating)) {
    repeating_forms <- repeating |>
      dplyr::pull("form_name") |>
      unique() |>
      na.omit()

    if (ncol(repeating) == 2) {
      repeating_events <-
        repeating |>
        dplyr::filter(is.na(.data$form_name)) |>
        dplyr::pull("event_name")
    } else {
      repeating_events <- "No_repeating_events_in_this_project"
    }
  } else {
    repeating_forms <- "No_repeating_forms_in_this_project"
    repeating_events <- "No_repeating_events_in_this_project"
  }

  if (
    !form_origin %in% repeating_forms &&
      !any(possible_events %in% repeating_events)
  ) {
    removed_redcap_vars <- c(removed_redcap_vars, "redcap_instance_number")
  }

  # Remove event name only if the form belongs to a single event
  if (length(possible_events) == 1) {
    removed_redcap_vars <- c(removed_redcap_vars, "redcap_event_name")
  }

  selected_data |>
    dplyr::select(-tidyselect::any_of(removed_redcap_vars))
}


#' Simplify a selection by dropping RedCap structure variables (conservative)
#'
#' Remove RedCap structural columns (`redcap_form_name`,
#' `redcap_instance_type`, and, when safe, `redcap_event_name` and
#' `redcap_instance_number`) from a data frame or list of data frames.
#'
#' @param selected_data A data frame or list of data frames (typically the
#' output of `ody_rc_select()` or `ody_rc_select_form()`).
#' @param join Logical. If TRUE and `selected_data` is a list of data frames,
#' the simplified data frames will be joined with `dplyr::full_join` by all
#' the common columns. Defaults to `FALSE`: joining forms coming from
#' different events/repeating structures can create unexpected many-to-many
#' cross joins, so it is left to the user to decide, on a case by case basis,
#' whether `join = TRUE` is appropriate.
#'
#' @return A simplified data frame or list of data frames without the
#' RedCap structural columns that can be safely removed.
#'
#' @details
#' This function only relies on information that is stable and does not
#' depend on how much data has been collected so far:
#'
#' - `redcap_form_name` and `redcap_instance_type` are always removed, since
#'   they never carry information useful for downstream analysis once a
#'   selection has been made.
#' - `redcap_event_name` is removed only if the form belongs to a single
#'   possible event, according to `forms_events_mapping` (project design
#'   metadata, unaffected by REDCap API privilege restrictions).
#' - `redcap_instance_number` is removed only if the form belongs to a single
#'   possible event **and** the already selected data has at least one row
#'   (to rule out the vacuous case of no data at all) with
#'   `redcap_instance_number` equal to `NA` in every row. If the form appears in
#'   more than one event,
#'   or if there is no data at all yet, `redcap_instance_number` is
#'   never removed.
#'
#' Because of these rules, the output of this function is stable across
#' successive imports of the same project as more data is collected: a
#' column is only dropped when it can be shown, from stable metadata or from
#' data actually observed, that it carries no information yet.
#'
#' Empty selections (0-row tibbles produced by `ody_rc_select()` for forms
#' without data yet or for variables without a column in the export) are
#' also handled. Since they contain no `redcap_form_name` value to inspect,
#' the origin form is recovered from the list element name (selections made
#' with `.if_different_forms = "list"` are named by form). If the form can
#' be determined, the usual rules apply using `forms_events_mapping`; if it
#' cannot (a bare empty data frame), `redcap_event_name` and
#' `redcap_instance_number` are conservatively kept. Note that
#' `redcap_instance_number` is never removed from an empty selection, so
#' with `join = TRUE` it may appear as an all-`NA` column even if the other
#' forms could drop it.
#'
#' This function supersedes `ody_rc_simplify_selection()`, which relied on
#' the `repeating` attribute inferred from the data (now the only option
#' since `repeatingFormsEvents` is no longer exportable with standard API
#' privileges) and could therefore give a different (and potentially unsafe)
#' answer for the same project depending on when it was imported or which
#' data access groups the importing user could see.
#'
#' @export
ody_rc_simplify_selection2 <- function(
  selected_data,
  join = FALSE
) {
  event_mapping <- attr(selected_data, "forms_events_mapping")

  if (is.data.frame(selected_data)) {
    return(simplify_selection2(selected_data, event_mapping))
  }

  # The list names are the form names (set by ody_rc_select), which is the
  # only place where the origin form of an empty selection (0-row tibble
  # from a form without data yet) is recorded.
  simp_data <- purrr::imap(
    selected_data,
    ~ simplify_selection2(
      .x,
      event_mapping,
      form_fallback = if (is.character(.y)) .y else NULL
    )
  )

  if (join) {
    simp_data <-
      simp_data |>
      purrr::reduce(dplyr::full_join) |>
      suppressMessages()
  }

  attr(simp_data, "meddra_codes") <- attr(selected_data, "meddra_codes")
  attr(simp_data, "meddra_fields") <- attr(selected_data, "meddra_fields")
  attr(simp_data, "atc_codes") <- attr(selected_data, "atc_codes")
  attr(simp_data, "atc_fields") <- attr(selected_data, "atc_fields")

  simp_data
}

# Helper function of ody_rc_simplify_selection2. Conservative logic: only
# drops redcap_event_name/redcap_instance_number when this is guaranteed safe
# from stable metadata (forms_events_mapping) or from data actually observed
# (never from data absence).
simplify_selection2 <- function(
  selected_data,
  event_mapping,
  form_fallback = NULL
) {
  form_origin <- unique(selected_data$redcap_form_name)

  # Empty selections (forms without data yet) have no redcap_form_name to
  # inspect; the form is recovered from the list element name when
  # available.
  if (length(form_origin) == 0) {
    form_origin <- form_fallback
  }

  if (!is.null(event_mapping) && length(form_origin) > 0) {
    possible_events <-
      event_mapping |>
      dplyr::filter(.data$form == form_origin) |>
      dplyr::pull("unique_event_name")
  } else if (!is.null(event_mapping)) {
    # The form cannot be determined (bare empty data frame): the mapping
    # cannot be consulted, so redcap_event_name is conservatively kept.
    possible_events <- character(0)
  } else {
    possible_events <- "Classic_project_with_no_events"
  }

  # redcap_form_name and redcap_instance_type never carry useful information
  # once a selection has been made.
  removed_redcap_vars <- c("redcap_form_name", "redcap_instance_type")

  # redcap_event_name and redcap_instance_number are only removed if the form
  # belongs to a single possible event. If it belongs to more than one event,
  # neither column is ever removed.
  if (length(possible_events) == 1) {
    removed_redcap_vars <- c(removed_redcap_vars, "redcap_event_name")

    # redcap_instance_number is removed only if there is at least one row
    # (to avoid the vacuous TRUE that all(is.na(x)) returns on an empty
    # vector) and, in every row, redcap_instance_number is NA. This is a
    # direct confirmation from observed data, not an inference: REDCap
    # assigns an instance number from the first repetition of any repeating
    # structure, so an observed NA rules out repetition.
    if (
      nrow(selected_data) > 0 &&
        all(is.na(selected_data$redcap_instance_number))
    ) {
      removed_redcap_vars <- c(removed_redcap_vars, "redcap_instance_number")
    }
  }

  selected_data |>
    dplyr::select(-tidyselect::any_of(removed_redcap_vars))
}


#' Select variables from a REDCap import
#'
#' @details
#' Variables whose form has no data yet in the import (the form was dropped
#' when nesting because all its values were missing), and variables defined
#' in the metadata but without a column in the export (e.g. `descriptive`
#' fields), cannot be selected. In both cases a warning is issued and a
#' 0-row tibble with the usual structure is returned, so pipelines do not
#' break. In the `.if_different_forms = "join"` path this becomes an all-`NA`
#' column. Selecting by the name of a form without data returns an empty
#' tibble with a single warning.
#'
#' @param rc_data REDCap data imported with `ody_rc_import()`.
#' @param ... Variable names to select. You can also pass a form name to select
#'   all variables from that form (unless `.accept_form_name = FALSE`).
#' @param .is_vector Logical. If `TRUE`, the first element in `...` is treated
#'   as a character vector containing variable names.
#' @param .if_different_forms How to handle selections spanning multiple forms:
#'   - `"list"`: returns one data frame per form (as a list), avoiding cross-form joins.
#'   - `"join"`: returns a single joined data frame (may introduce structural `NA`s).
#' @param .select_aux Logical. If `TRUE`, selected checkbox variables are
#'   replaced by their auxiliary columns (`___` columns; one TRUE/FALSE column
#'   per checkbox level).
#' @param .include_aux Logical. When selecting by form name, include all
#'   auxiliary checkbox columns from that form.
#' @param .accept_form_name Logical. If `TRUE` (default), a form name in `...`
#'   selects all variables in that form. Set to `FALSE` when a variable has the
#'   same name as a form and you want that variable only. For form-level
#'   selection, `ody_rc_select_form()` is recommended.
#'
#' @return A tibble with the selected variables.
#' @export
ody_rc_select <- function(
  rc_data,
  ...,
  .is_vector = FALSE,
  .if_different_forms = c("list", "join"),
  .select_aux = FALSE,
  .include_aux = FALSE,
  .accept_form_name = TRUE
) {
  .if_different_forms <- rlang::arg_match(.if_different_forms)

  sel_vars <- purrr::map(
    rlang::enquos(...),
    rlang::quo_get_expr
  ) |>
    purrr::map(as.character) |>
    purrr::reduce(c) |>
    unique()

  # trick to permit character vectors
  if (.is_vector) {
    sel_vars <- get(sel_vars[1])
  }

  if (names(rc_data)[1] == "redcap_event_name") {
    select_rc_function <- select_rc_long
  } else {
    select_rc_function <- select_rc_classic
  }

  metadata <- attr(rc_data, "metadata")
  checkbox_aux <- attr(rc_data, "checkbox_aux")

  # If a form name is provided, all the variables of the form are extracted
  if (
    length(sel_vars) == 1 &&
      sel_vars %in% unique(metadata$form_name) &&
      .accept_form_name
  ) {
    current_form <- metadata |>
      dplyr::filter(
        .data[["form_name"]] == sel_vars
      ) |>
      dplyr::pull("form_name") |>
      unique()

    # The form may have no data yet in this import (it was dropped when
    # nesting because all its values were missing). Warn once and return an
    # empty tibble instead of failing variable by variable.
    if (!current_form %in% rc_forms_with_data(rc_data)) {
      cli::cli_warn(c(
        "Form {.val {current_form}} has no data in this import yet.",
        "i" = "Returning an empty tibble."
      ))
      return(tibble::tibble())
    }

    # If the form contains phantom variables, the must be excluded since they do
    # not actually exist and the selection function would fail.
    phantom_vars <- attr(rc_data, "phantom_variables") |>
      dplyr::pull("field_name")

    sel_vars <- metadata |>
      dplyr::filter(
        .data[["form_name"]] == current_form,
        !(.data[["field_name"]] %in% phantom_vars)
      ) |>
      dplyr::pull("field_name")

    if (.include_aux) {
      checkbox_vars <- metadata |>
        dplyr::filter(
          .data$field_name %in% sel_vars,
          .data$field_type == "checkbox"
        ) |>
        dplyr::pull("field_name") |>
        stringr::str_c(collapse = "|")

      needed_aux <- stringr::str_subset(checkbox_aux, checkbox_vars)

      sel_vars <- c(sel_vars, needed_aux)
    }
  } else if (.select_aux) {
    # If the selection includes variables from a form and .select_aux = TRUE, all
    # auxiliary checkbox variables of the selected variables will be added.
    checkbox_vars <- metadata |>
      dplyr::filter(
        .data$field_name %in% sel_vars,
        .data$field_type == "checkbox"
      ) |>
      dplyr::pull("field_name")

    if (length(checkbox_vars) > 0) {
      checkbox_vars_patterns <- stringr::str_c(
        "^",
        checkbox_vars,
        "___"
      ) |>
        stringr::str_c(collapse = "|")

      needed_aux <- stringr::str_subset(checkbox_aux, checkbox_vars_patterns)

      sel_vars <- c(
        stringr::str_subset(
          sel_vars,
          stringr::str_c("^", checkbox_vars, "$") |>
            stringr::str_c(collapse = "|"),
          negate = TRUE
        ),
        needed_aux
      )
    }
  }

  if (.if_different_forms == "join") {
    selection <- purrr::map(
      sel_vars,
      function(x) select_rc_function(rc_data, x, metadata, checkbox_aux)
    ) |>
      purrr::reduce(dplyr::full_join) |>
      suppressMessages()
  } else {
    extracted_vars <- tibble::tibble(
      variables = purrr::map(
        sel_vars,
        function(x) select_rc_function(rc_data, x, metadata, checkbox_aux)
      ),
      # The form is deduced from the metadata (not from the selected data)
      # so that empty selections (0-row tibbles) are still grouped under
      # their form.
      form = purrr::map_chr(
        sel_vars,
        ~ metadata$form_name[
          metadata$field_name == stringr::str_remove(.x, "___.+$")
        ][1]
      )
    ) |>
      tidyr::nest(data = "variables")

    extracted_list <- purrr::map(
      extracted_vars[[2]],
      ~ purrr::reduce(.[[1]], dplyr::full_join)
    ) |>
      suppressMessages()

    names(extracted_list) <- extracted_vars$form

    if (length(extracted_list) == 1) {
      selection <- extracted_list[[1]]
    } else {
      selection <- extracted_list
    }
  }

  # If the selected vars are meddra variables, dictionary is passed to the final
  # result
  if (any(sel_vars %in% attr(rc_data, "meddra_fields"))) {
    all_meddra <- attr(rc_data, "meddra_fields")
    attr(selection, "meddra_fields") <- sel_vars[sel_vars %in% all_meddra]
    attr(selection, "meddra_codes") <- attr(rc_data, "meddra_codes")
  }

  # If the selected vars are ATC variables, dictionary is passed to the final
  # result
  if (any(sel_vars %in% attr(rc_data, "atc_fields"))) {
    all_atc <- attr(rc_data, "atc_fields")
    attr(selection, "atc_fields") <- sel_vars[sel_vars %in% all_atc]
    attr(selection, "atc_codes") <- attr(rc_data, "atc_codes")
  }

  # Attributes needed to simplify selection
  ## Selected forms
  if (is.data.frame(selection)) {
    forms <- unique(selection$redcap_form_name)
  } else {
    forms <- names(selection)
  }
  event_mapping <- attr(rc_data, "forms_events_mapping")
  if (!is.null(event_mapping)) {
    attr(selection, "forms_events_mapping") <- event_mapping |>
      dplyr::filter(.data$form %in% forms)
  }

  repeating <- attr(rc_data, "repeating")
  if (!is.null(repeating)) {
    repeating_forms <-
      repeating |>
      dplyr::filter(.data$form_name %in% forms)

    if (!is.null(event_mapping) && any(names(repeating) == "event_name")) {
      repeating_events <-
        repeating |>
        dplyr::filter(
          is.na(.data$form_name),
          .data$event_name %in%
            (event_mapping |>
              dplyr::filter(.data$form %in% forms) |>
              dplyr::pull("unique_event_name"))
        )
    } else {
      repeating_events <-
        tibble::tibble(
          event_name = character(0),
          form_name = character(0)
        )
    }

    repeating_all <- dplyr::bind_rows(
      repeating_forms,
      repeating_events
    )

    if (nrow(repeating_all) > 0) {
      attr(selection, "repeating") <-
        dplyr::bind_rows(
          repeating_forms,
          repeating_events
        )
    }
  }

  selection
}


#' Select variables from a specific form in a RedCap import
#'
#' @details
#' A form defined in the metadata but without data yet in the import (it was
#' dropped when nesting because all its values were missing) cannot be
#' selected. In that case a warning is issued and a 0-row tibble is returned,
#' so pipelines do not break. This mirrors the behaviour of `ody_rc_select()`
#' when selecting by form name.
#'
#' @param rc_data A RedCap data import (typically the output of `ody_rc_import`).
#' @param form_name The name (as an expression or character) of the form from which to select variables.
#' @param .form_name_is_character Logical. If TRUE, `form_name` is assumed to be a character name.
#'
#' @return A tibble containing data from the specified form.
#' @export
ody_rc_select_form <- function(
  rc_data,
  form_name,
  .form_name_is_character = FALSE
) {
  subject_id <- attr(rc_data, "id_var")

  if (!.form_name_is_character) {
    form_name <- rlang::as_name(rlang::enquo(form_name))
  }

  available_forms <- attr(rc_data, "forms")$instrument_name

  if (!(form_name %in% available_forms)) {
    stop(
      stringr::str_c(
        "The form '",
        form_name,
        "' does not exist in the RedCap import.\n ",
        "Available forms are: ",
        stringr::str_c(available_forms, collapse = "\n")
      )
    )
  }

  # The form may have no data yet in this import (it was dropped when
  # nesting because all its values were missing). Warn once and return an
  # empty tibble, mirroring ody_rc_select()'s form-name path.
  if (!form_name %in% rc_forms_with_data(rc_data)) {
    cli::cli_warn(c(
      "Form {.val {form_name}} has no data in this import yet.",
      "i" = "Returning an empty tibble."
    ))
    return(tibble::tibble())
  }

  events_mapping <- attr(rc_data, "forms_events_mapping")

  if (is.null(events_mapping)) {
    selected_form <-
      rc_data |>
      dplyr::filter(.data$redcap_form_name == form_name) |>
      dplyr::select(-"redcap_repeating_form") |>
      tidyr::unnest("redcap_form_data") |>
      dplyr::relocate(tidyselect::any_of(subject_id), .before = 1)
  } else {
    events <-
      attr(rc_data, "forms_events_mapping") |>
      dplyr::filter(.data$form == form_name) |>
      dplyr::pull("unique_event_name")

    selected_form <-
      rc_data |>
      dplyr::filter(.data$redcap_event_name %in% events) |>
      dplyr::select("redcap_event_name", "redcap_event_data") |>
      tidyr::unnest("redcap_event_data") |>
      dplyr::filter(.data$redcap_form_name == form_name) |>
      dplyr::select(-"redcap_repeating_form") |>
      tidyr::unnest("redcap_form_data") |>
      dplyr::relocate(tidyselect::any_of(subject_id), .before = 1)
  }

  sel_vars <- names(selected_form)
  # If the selected vars are meddra variables, dictionary is passed to the final
  # result
  if (any(sel_vars %in% attr(rc_data, "meddra_fields"))) {
    all_meddra <- attr(rc_data, "meddra_fields")
    attr(selected_form, "meddra_fields") <- sel_vars[sel_vars %in% all_meddra]
    attr(selected_form, "meddra_codes") <- attr(rc_data, "meddra_codes")
  }

  # If the selected vars are ATC variables, dictionary is passed to the final
  # result
  if (any(sel_vars %in% attr(rc_data, "atc_fields"))) {
    all_atc <- attr(rc_data, "atc_fields")
    attr(selected_form, "atc_fields") <- sel_vars[sel_vars %in% all_atc]
    attr(selected_form, "atc_codes") <- attr(rc_data, "atc_codes")
  }

  selected_form
}


# Helper function used in viewer apps that directly assume variable is
# a vector
rc_select_viewer <- function(
  rc_data,
  sel_vars,
  .if_different_forms = c("list", "join"),
  .include_aux = FALSE
) {
  .if_different_forms <- rlang::arg_match(.if_different_forms)

  if (names(rc_data)[1] == "redcap_event_name") {
    select_rc_function <- select_rc_long
  } else {
    select_rc_function <- select_rc_classic
  }

  metadata <- attr(rc_data, "metadata")
  checkbox_aux <- attr(rc_data, "checkbox_aux")

  # If a form name is provided, all the variables of the form are extracted
  if (length(sel_vars) == 1 && sel_vars %in% unique(metadata$form_name)) {
    current_form <- metadata |>
      dplyr::filter(
        .data[["form_name"]] == sel_vars
      ) |>
      dplyr::pull("form_name") |>
      unique()

    # If the form contains phantom variables, the must be excluded since they do
    # not actually exist and the selection function would fail.
    phantom_vars <- attr(rc_data, "phantom_variables") |>
      dplyr::pull("field_name")

    sel_vars <- metadata |>
      dplyr::filter(
        .data[["form_name"]] == current_form,
        !(.data[["field_name"]] %in% phantom_vars)
      ) |>
      dplyr::pull("field_name")

    if (.include_aux) {
      checkbox_vars <- metadata |>
        dplyr::filter(
          .data$field_name %in% sel_vars,
          .data$field_type == "checkbox"
        ) |>
        dplyr::pull("field_name") |>
        stringr::str_c(collapse = "|")

      needed_aux <- stringr::str_subset(checkbox_aux, checkbox_vars)

      sel_vars <- c(sel_vars, needed_aux)
    }
  }

  if (.if_different_forms == "join") {
    purrr::map(
      sel_vars,
      function(x) select_rc_function(rc_data, x, metadata, checkbox_aux)
    ) |>
      purrr::reduce(dplyr::full_join) |>
      suppressMessages()
  } else {
    extracted_vars <- tibble::tibble(
      variables = purrr::map(
        sel_vars,
        function(x) select_rc_function(rc_data, x, metadata, checkbox_aux)
      ),
      form = purrr::map(
        .data$variables,
        ~ .$redcap_form_name |> unique()
      )
    ) |>
      tidyr::nest(data = .data$variables)

    extracted_list <- purrr::map(
      extracted_vars[[2]],
      ~ purrr::reduce(.[[1]], dplyr::full_join)
    ) |>
      suppressMessages()

    names(extracted_list) <- extracted_vars$form

    if (length(extracted_list) == 1) {
      extracted_list[[1]]
    } else {
      extracted_list
    }
  }
}

#' Filter a RedCap import by subject id
#'
#' @param redcap_data RedCap data import.
#' @param subjects_vector Vector with the subjects id's to be kept.
#'
#' @return A filtered RedCap import.
#' @export
ody_rc_filter_subject <- function(redcap_data, subjects_vector) {
  id_var <- attr(redcap_data, "id_var")

  if (names(redcap_data)[1] == "redcap_event_name") {
    result <- tidyr::unnest(redcap_data, cols = "redcap_event_data") |>
      dplyr::mutate(
        redcap_form_data = purrr::map(
          .data$redcap_form_data,
          ~ dplyr::filter(., .data[[id_var]] %in% subjects_vector)
        )
      ) |>
      tidyr::nest(redcap_event_data = "redcap_form_name":"redcap_form_data")
  } else {
    result <- redcap_data |>
      dplyr::mutate(
        redcap_form_data = purrr::map(
          .data$redcap_form_data,
          ~ dplyr::filter(., .data[[id_var]] %in% subjects_vector)
        )
      )
  }

  attributes(result) <- attributes(redcap_data)
  attr(result, "subjects") <- subjects_vector

  result
}


#' Clean overlapping user-missing codes in labelled variables
#'
#' Removes user-defined missing codes (`labelled::na_values`) that overlap with
#' existing value labels (`labelled::val_labels`) in each column of a data
#' frame. This helps avoid conflicts before formatting or converting labelled
#' variables.
#'
#' @param rc_df A data frame (typically obtined from `ody_rc_select`) with
#' labelled variables.
#'
#' @return A data frame with updated user-defined missing codes.
#'
#' @details
#' For each column, if any value in `na_values` is also present among
#' `val_labels`, the overlapping values are removed from `na_values`.
#' Informative messages are emitted indicating which codes were removed and from
#' which variable.
#'
#' @export
ody_rc_clean_missing_codes <- function(rc_df) {
  purrr::map2_df(
    rc_df,
    names(rc_df),
    function(x, y) {
      current_na <- labelled::na_values(x)
      variable_labels <- labelled::val_labels(x)

      # Si no hay user-defined missing codes o no hay etiquetas de valor, se
      # devuelve la variable sin cambios.
      if (is.null(current_na) || is.null(variable_labels)) {
        return(x)
      }

      # Índice de los valores de etiquetas que se superponen con los missing
      # codes.
      values_overlap_index <- variable_labels %in% current_na

      if (sum(values_overlap_index) == 0) {
        return(x)
      }

      overlapped_values <- variable_labels[values_overlap_index]

      # Se extrae de los missing codes aquellos que se superponen con las etiquetas de valor.
      no_overlapped_na <- current_na[!current_na %in% overlapped_values]
      if (length(no_overlapped_na) == 0) {
        no_overlapped_na <- NULL
      }

      labelled::na_values(x) <- no_overlapped_na
      cli::cli_alert_info(
        stringr::str_c(
          stringr::str_c(overlapped_values, collapse = ", "),
          " removed from missing data codes of ",
          y,
          " due to overlap with value labels."
        )
      )
      x
    }
  )
}


#' Format RedCap variables
#'
#' Format all variables from an ody_rc_select dataframe according to the
#' variable metadata.
#'
#' @param rc_df Dataframe derived from a RedCap import with ody_rc_select
#' @param keep_user_na Logical. Should user defined missing values be kept? Default is FALSE, so when formatting, user defined missing values are replaced by regular NAs.
#' @param clean_missing_codes Logical. Should user defined missing codes that
#' overlap with value labels be cleaned before formatting? Default is FALSE.
#' This is usefull in those rare occasions when the label of a variable value is
#' equal to one of the user defined missing codes (e.g "OTH" in the UNLOCK
#' project is a missing data code and also a data label in tum_histology)
#'
#' @details
#' Formatting is performed as follows:
#' - Values defined as numeric in redcap -> as.numeric (also
#'   redcap_repeat_instance).
#' - Values defined as date in redcap -> ymd
#' - Values defined as datetime in redcap -> ymd_hm
#' - Values labelled in redcap -> to_factor
#' - Other -> as.character
#' - User defined missing values -> NA
#'
#' @return A tibble
#' @export
ody_rc_format <- function(
  rc_df,
  keep_user_na = FALSE,
  clean_missing_codes = FALSE
) {
  if (clean_missing_codes) {
    rc_df <- ody_rc_clean_missing_codes(rc_df)
  }

  dplyr::mutate(
    rc_df,
    dplyr::across(
      tidyselect::everything(),
      function(x) {
        label <- attr(x, "label")
        labels <- labelled::val_labels(x)

        if (is.null(label)) {
          return(x)
        }

        if (keep_user_na) {
          labelled::na_values(x) <- NULL
          if (is.null(labels)) {
            return(as.character(x))
          }
        }

        x_no_user_na <- labelled::user_na_to_na(x)

        if (
          stringr::str_detect(label, "(number\\)$)|(integer\\)$)|(calc\\)$)")
        ) {
          result <- labelled::unlabelled(x_no_user_na) |>
            as.numeric()
        } else if (!is.null(labels)) {
          result <- labelled::to_factor(x_no_user_na)
          attr(result, "label") <- NULL
        } else if (stringr::str_detect(label, ":date_.+\\)$")) {
          result <- lubridate::ymd(x_no_user_na)
        } else if (stringr::str_detect(label, ":datetime_.+\\)$")) {
          result <- lubridate::ymd_hm(x_no_user_na)
        } else if (stringr::str_detect(label, ":time\\)$")) {
          result <- lubridate::hm(x_no_user_na)
        } else if (stringr::str_detect(label, "truefalse\\)$")) {
          result <- unclass(x_no_user_na) |>
            as.numeric() |>
            as.logical()
        } else {
          result <- as.character(x_no_user_na)
        }
        result
      }
    )
  )
}


#' Translate MedDRA Codes
#'
#' Replace MedDRA codes in the dataframe with their corresponding descriptions.
#'
#' @param rc_df A dataframe obtained from a RedCap import using the function `ody_rc_select`.
#'
#' @return A dataframe with MedDRA codes substituted by their corresponding labels.
#'
#' @export
ody_rc_translate_meddra <- function(rc_df) {
  meddra_fields <- attr(rc_df, "meddra_fields")

  if (is.null(meddra_fields)) {
    return(rc_df)
  }

  rc_df |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(meddra_fields),
        function(x) {
          tibble::tibble(
            code = x
          ) |>
            dplyr::left_join(attr(rc_df, "meddra_codes"), by = "code") |>
            dplyr::pull("label")
        }
      )
    )
}


#' Translate ATC Codes
#'
#' Replace ATC codes in the dataframe with their corresponding descriptions.
#'
#' @param rc_df A dataframe obtained from a RedCap import using the function `ody_rc_select`.
#'
#' @return A dataframe with ATC codes substituted by their corresponding labels.
#'
#' @export
ody_rc_translate_atc <- function(rc_df) {
  atc_fields <- attr(rc_df, "atc_fields")

  if (is.null(atc_fields)) {
    return(rc_df)
  }

  rc_df |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(atc_fields),
        function(x) {
          tibble::tibble(
            code = x
          ) |>
            dplyr::left_join(attr(rc_df, "atc_codes"), by = "code") |>
            dplyr::pull("label")
        }
      )
    )
}


# Helper function to wait until a local TCP port is ready.
wait_for_local_port <- function(
  port,
  host = "127.0.0.1",
  timeout = 8,
  interval = 0.1
) {
  cli::cli_alert_info("Starting viewer app...")

  deadline <- Sys.time() + timeout

  repeat {
    con <- suppressWarnings(
      try(
        socketConnection(
          host = host,
          port = port,
          open = "r+",
          blocking = TRUE,
          timeout = 1
        ),
        silent = TRUE
      )
    )

    if (!inherits(con, "try-error")) {
      close(con)
      cli::cli_alert_success("Viewer ready")
      return(TRUE)
    }

    if (Sys.time() >= deadline) {
      cli::cli_alert_warning("Connection timeout")
      return(FALSE)
    }

    Sys.sleep(interval)
  }
}


#' View a RedCap project
#'
#' Launch the REDCap Viewer.
#'
#' @param data_app Imported data by `ody_rc_import()` (must be labelled and
#' nested).
#' If no data provided, the function looks for a `redcap_data` object in the
#' caller environment. If not found, the viewer is launched with no data and the
#' user can upload a RedCap import from the app interface.
#' @param bg_process Logical. If TRUE (default), the viewer is launched in a
#' background process, allowing the user to continue working in the R session.
#' If FALSE, the viewer runs in the current R session, blocking it until the
#' viewer is closed.
#'
#'
#' @details
#' "RedCap Viewer" addin calls to this function.
#'
#' If `data_app` is provided, just click on the app submit button without
#' providing a token. The viewer will be launched with the provided data.
#'
#' The viewer is launched in a separate process. If RStudio is detected, it uses
#' `rstudioapi::jobRunScript` to launch the viewer in a background R session.
#' Otherwise, it uses `callr::r_bg` to start a new R process that runs the Shiny
#' app. In such cases, process management is handled by storing the background
#' process object in the caller environment (the global environment most of the
#' cases) with a unique name with the pattern `redcap_viewer:<port_number>`. A
#' process can be killed with `<process_name>$kill()`. The function
#' `ody_rc_kill_viewers()` can be used to kill all viewer processes at once and
#' remove the corresponding objects from the environment.
#'
#' @export
ody_rc_view <- function(data_app = NULL, bg_process = TRUE) {
  rlang::check_installed(c(
    "DT",
    "bsicons",
    "shiny",
    "callr",
    "httpuv",
    "bslib",
    "shinycssloaders",
    "reactablefmtr",
    "htmltools",
    "openxlsx2",
    "shinyalert",
    "shinytitle",
    "shinyjs",
    "waiter",
    "ggridges"
  ))

  viewer_location <- system.file(
    "redcap_data_viewer",
    package = "odytools"
  )

  if (
    is.null(data_app) &&
      rlang::env_has(env = rlang::caller_env(), "redcap_data")
  ) {
    data_app <- rlang::env_get(env = rlang::caller_env(), "redcap_data")
  }

  if (!is.null(data_app)) {
    save(data_app, file = stringr::str_c(viewer_location, "/data_app.RData"))
  }

  if (Sys.getenv("RSTUDIO") == "1" && bg_process) {
    rstudioapi::jobRunScript(
      stringr::str_c(viewer_location, "/data_viewer_runner.R")
    )
  } else if (Sys.getenv("POSITRON") == "1" && bg_process) {
    viewer_port <- httpuv::randomPort()

    process_name <- stringr::str_c("redcap_viewer:", viewer_port)

    assign(
      process_name,
      callr::r_bg(
        function(viewer_location, viewer_port) {
          shiny::runApp(viewer_location, port = viewer_port)
        },
        args = list(
          viewer_location = viewer_location,
          viewer_port = viewer_port
        )
      ),
      envir = rlang::caller_env()
    )

    wait_for_local_port(viewer_port)

    url <- stringr::str_c("http://127.0.0.1:", viewer_port)

    # Open with the OS default browser.
    # On Windows, cmd/start resolves the URL using the default HTTP handler.
    if (.Platform$OS.type == "windows") {
      system2("cmd.exe", args = c("/c", "start", "", url))
    } else {
      utils::browseURL(url)
    }
  } else {
    shiny::runApp(viewer_location)
  }
}


#' Kill all RedCap Viewer processes
#'
#' This function searches for all viewer processes launched by `ody_rc_view()`
#' in the caller environment (typically the global environment) and kills them.
#' It also removes the corresponding process objects from the environment.
#'
#' @export
ody_rc_kill_viewers <- function() {
  viewer_process <-
    ls(
      pattern = "^redcap_viewer:\\d+$",
      envir = rlang::global_env()
    )

  if (length(viewer_process) == 0) {
    cli::cli_alert_info("No viewer processes found.")
    return(invisible())
  }

  purrr::walk(
    viewer_process,
    ~ rlang::env_get(rlang::global_env(), .x)$kill()
  )

  rm(list = viewer_process, envir = rlang::global_env())

  cli::cli_alert_info(
    stringr::str_c(
      "Killed viewer processes:\n",
      stringr::str_c(viewer_process, collapse = "\n")
    )
  )
}

# Helper function to check inside get_conditions_from_metadata whether the
# the data_frame can be actually filtered by the elements of the
# conditions_list.
filter_condition <- function(data_frame, condition) {
  data_frame |>
    dplyr::filter(eval(str2lang(condition)))
}


# Helper functions to create a conditions_list from redcap metadata.
get_conditions_from_metadata <- function(data_frame, metadata, missing_codes) {
  needed_meta <- metadata |>
    dplyr::filter(
      .data$field_name %in% names(data_frame),
      !is.na(.data$branching_logic)
    )

  missing_value <- stringr::str_c(
    missing_codes$raw_value,
    collapse = "|"
  )

  if (nrow(needed_meta) > 0) {
    external_branching <- needed_meta |>
      dplyr::filter(
        stringr::str_detect(
          .data$branching_logic,
          "\\[.+\\]\\[.+\\]|event-name|current-instance|user-role-name"
        )
      ) |>
      dplyr::pull("field_name")

    if (length(external_branching) > 0) {
      warning(
        "External branching detected for variables\n",
        stringr::str_c(external_branching, collapse = "\n"),
        "\nExternal branching is still not implemented"
      )
    }

    pre_list <- needed_meta |>
      dplyr::filter(!(.data$field_name %in% external_branching)) |>
      dplyr::select("field_name", "branching_logic") |>
      dplyr::mutate(
        # RedCap logic is translated into R languaje
        r_branch = stringr::str_replace_all(
          .data$branching_logic,
          missing_value,
          "user_na"
        ) |>
          # Checkbox variables to especific check box column
          stringr::str_replace_all("\\((\\d+)\\)", "___\\1") |>
          stringr::str_replace_all(
            # RedCap empty to regular R na
            "\\[([^\\[]+)\\] *<> *['\"]{2}",
            "!labelled::is_regular_na\\(\\1\\)"
          ) |>
          stringr::str_replace_all(
            # RedCap declared missing to user defined R na
            "\\[([^\\[]+)\\] *<> *['\"]user_na['\"]",
            "!labelled::is_user_na\\(\\1\\)"
          ) |>
          # Some easy symbol translations
          stringr::str_remove_all("\\[|\\]") |>
          stringr::str_replace_all("=", "==") |>
          stringr::str_replace_all("<>", "!=") |>
          stringr::str_replace_all(" or ?| ?or ", " | ") |>
          stringr::str_replace_all(" and ?| ?and ", " & ") |>
          # Delete possible duplicates of is_user_na
          stringr::str_replace_all("(.*labelled::is_user_na.+)\\1+", "\\1"),
        cond = stringr::str_c(
          .data$field_name,
          " = ",
          "\"",
          .data$r_branch,
          "\""
        )
      ) |>
      dplyr::pull("cond")

    conditions_list <- stringr::str_c(
      "list(",
      stringr::str_c(pre_list, collapse = ", "),
      ")"
    ) |>
      str2lang() |>
      eval()
  } else {
    conditions_list <- NULL
  }

  # We need to check if the conditions are actually filterable since variables
  # outside the data_frame can be used in the conditions. This is not suported
  # by the current implementation because ody_verify_completeness (the function
  # in charge of checking the conditions) only checks for the conditional presence
  # of variables in the current data_frame.

  secure_filter_conditions <- purrr::possibly(filter_condition)

  ok_index <- purrr::map_lgl(
    conditions_list,
    ~ secure_filter_conditions(data_frame, .) |>
      is.data.frame()
  )

  if (sum(ok_index) < length(conditions_list)) {
    warning(
      "Some conditions are not filterable because they use variables not present in the data frame. These conditions will be ignored."
    )
  }

  conditions_list[ok_index]
}


#' Verify Completeness of a RedCap-derived dataframe
#'
#' @param data_frame The data frame to verify.
#' @param id_var Variable used as ID. By default the functions looks at the "id_var" attribute of redcap_data.
#' @param count_user_na If FALSE (the default) only regular missing values are count as missing values. Set this argument to TRUE to also take into account the explicit user defined missing values.
#' @param conditions_list A list to define the conditional presence of the variables. Needed when the presence of a variable depends on the value of other variable. By default the list is based on the branching logic defined in the metadata.
#' @param metadata Used metadata if conditions_list = "from_metadata". By default, the function gets it from the attribute "metadata" of the redcap_data.
#' @param missing_codes Redcap_data missing codes. Only needed if conditions_list is based on the metadata. By default is the attribute "missing_codes".
#' @param report Render a report or output a tibble?
#' @param opt_reactable Extra options provided by ody_options. To ody_rc_completeness it only applies border_color.
#'
#' @return An html report or a tibble
#' @export
ody_rc_completeness <- function(
  data_frame,
  id_var = attr(get("redcap_data"), "id_var"), # Use get to avois check warnings.
  count_user_na = FALSE,
  conditions_list = "from_metadata",
  metadata = attr(get("redcap_data"), "metadata"),
  missing_codes = attr(get("redcap_data"), "missing"),
  report = TRUE,
  opt_reactable = ody_options()
) {
  rlang::check_installed(c(
    "htmltools",
    "reactablefmtr"
  ))

  data_frame <- data_frame |>
    dplyr::select(-dplyr::starts_with("redcap_")) |>
    dplyr::mutate(
      # All auxiliary checkbox variables (which are the only pure logical
      # variables) must be set as numeric so the condition filtering is done
      # properly.
      dplyr::across(dplyr::where(is.logical), as.numeric)
    )

  if (!count_user_na) {
    # easy trick, if user NAs must not be counted, all variables are set as
    # simple character so user NAs become a character.
    data_frame <- data_frame |>
      dplyr::mutate(
        dplyr::across(dplyr::everything(), as.character)
      )
  }

  if (!is.null(conditions_list) && conditions_list == "from_metadata") {
    conditions_list <- get_conditions_from_metadata(
      data_frame,
      metadata,
      missing_codes
    )
  }

  completeness <- ody_verify_completeness(
    data_frame,
    conditions_list = conditions_list,
    id_var = id_var
  )

  # We exclude auxiliary checkbox variables
  completeness_final_vars <- completeness$variable |>
    stringr::str_remove("___.+$") |>
    unique()
  completeness <- completeness |>
    dplyr::filter(.data$variable %in% completeness_final_vars)

  # Change back R translated conditions to RedCapian
  needed_meta <- metadata |>
    dplyr::filter(
      .data$field_name %in% names(data_frame),
      !is.na(.data$branching_logic)
    )
  if (nrow(needed_meta) > 0) {
    completeness <- completeness |>
      dplyr::left_join(
        needed_meta |>
          dplyr::select("field_name", "branching_logic"),
        by = c("variable" = "field_name")
      ) |>
      dplyr::mutate(
        condition = .data$branching_logic
      ) |>
      dplyr::select(-"branching_logic")
  }

  if (report) {
    report_completeness(completeness, opt_reactable = opt_reactable)
  } else {
    completeness
  }
}


#' Spread a Classic REDCap project into a 2D table
#'
#' The function ody_rc_spread takes a REDCap data object and spreads it into a
#' tibble with one row per subject (if the project has events it creates a list
#' of tibbles, one per event). This is useful for creating Excel exports.
#'
#' @param rc_data The object to spread. By default, a redcap_data object is used
#' if it exists in the caller environment.
#' @param join_events Logical. If set to TRUE and the project contains events, all events will be consolidated into a single tibble. By default, this is set to FALSE, which results in a list containing one tibble for each event being returned.
#'
#' @details If no data provided, the function checks whether there is a redcap_data object in the environment.
#'
#' @return A tibble
#' @export
ody_rc_spread <- function(rc_data = NULL, join_events = FALSE) {
  if (is.null(rc_data)) {
    if (!rlang::env_has(rlang::caller_env(), "redcap_data")) {
      stop("No redcap_data object found in the caller environment.")
    }
    rc_data <- rlang::env_get(rlang::caller_env(), "redcap_data")
  }

  if (!any(class(rc_data) == "odytools_redcap")) {
    stop("rc_data must be a redcap_data object imported with ody_rc_import.")
  }

  id_var <- attr(rc_data, "id_var")

  if (names(rc_data)[1] == "redcap_event_name") {
    spread_list <- purrr::map(
      rc_data$redcap_event_data,
      spreader,
      id_var,
      .progress = "Spreading"
    ) |>
      purrr::set_names(rc_data$redcap_event_name)

    if (join_events) {
      n_events_form <-
        attr(rc_data, "forms_events_mapping") |>
        dplyr::count(.data$form) |>
        dplyr::pull("n")
      # If a form appears in more than one event, we need to rename its variables
      # to avoid duplicates when joining all events together. Renaming is done
      # by adding the event name as prefix to all variables of the form.
      if (any(n_events_form > 1)) {
        spread_list <-
          purrr::map2(
            spread_list,
            names(spread_list),
            \(df_data, df_name) {
              dplyr::rename_with(
                df_data,
                ~ stringr::str_c(df_name, ., sep = "__"),
                !tidyselect::all_of(id_var)
              )
            }
          )
      }
      purrr::reduce(spread_list, dplyr::full_join, by = id_var)
    } else {
      spread_list
    }
  } else {
    spreader(rc_data, id_var)
  }
}

# Helper function to spread a redcap_data form data. It is used in ody_rc_spread
# for both classic and long formats.
spreader <- function(rc_data, id_var) {
  # Recalculate whether each form repeats based on its instance types,
  # preventing many-to-many joins when events repeat.
  rc_data <-
    rc_data |>
    dplyr::mutate(
      redcap_repeating_form = purrr::map_lgl(
        .data$redcap_form_data,
        ~ any(.$redcap_instance_type != "unique")
      )
    )

  has_repeating <- any(rc_data$redcap_repeating_form)
  has_unique <- any(!rc_data$redcap_repeating_form)

  if (has_unique) {
    spread_unique <- rc_data |>
      dplyr::filter(!.data$redcap_repeating_form) |>
      dplyr::pull(.data$redcap_form_data) |>
      purrr::map(
        ~ . |>
          dplyr::select(
            -redcap_instance_type,
            -redcap_instance_number,
            -tidyselect::matches("___")
          ) |>
          ody_rc_format()
      ) |>
      purrr::reduce(dplyr::full_join, by = id_var)
  }

  if (has_repeating) {
    spread_repeating <- rc_data |>
      dplyr::filter(.data$redcap_repeating_form) |>
      dplyr::pull(.data$redcap_form_data) |>
      purrr::map(
        ~ . |>
          ody_rc_format() |>
          dplyr::select(
            -redcap_instance_type,
            -tidyselect::matches("___")
          ) |>
          tidyr::pivot_wider(
            names_from = redcap_instance_number,
            values_from = c(
              -tidyselect::all_of(id_var),
              -redcap_instance_number
            ),
            names_vary = "slowest"
          )
      ) |>
      purrr::reduce(dplyr::full_join, by = id_var)
  }

  if (has_unique && has_repeating) {
    dplyr::full_join(spread_unique, spread_repeating, by = id_var)
  } else if (has_unique) {
    spread_unique
  } else {
    spread_repeating
  }
}


#' Add the redcap_data import date to a file name
#'
#' @param file_name The name of the file to be saved.
#' @param extension The extension of the file. Default is "csv".
#'
#' @return A string with the new file name.
#' @export
ody_rc_add_import_date <- function(file_name, extension = "csv") {
  loaded_date <- ody_rc_current(as_list = TRUE)$loaded |>
    stringr::str_remove_all("-|:") |>
    stringr::str_replace_all(" ", "_")

  stringr::str_c(file_name, "_", loaded_date, ".", extension)
}

#' Add the sites to a RedCap table
#'
#' @param tbl The table to add the site to.
#' @param rc_data The redcap_data object with the sites information as attribute
#' (the dag attribute of an ody_rc_import output). If NULL, the function will
#' look for a redcap_data object in the caller environment and use its dag attribute.
#' @param position The position of the site column. Default is 1.
#'
#' @return The same table with the site column added.
#' @export
ody_rc_add_site <- function(tbl, rc_data = NULL, position = 1) {
  if (is.null(rc_data)) {
    if (!rlang::env_has(rlang::caller_env(), "redcap_data")) {
      stop("No redcap_data object found.")
    }
    rc_data <- rlang::env_get(rlang::caller_env(), "redcap_data")
  }

  id_var <- attr(rc_data, "id_var")
  sites <- attr(rc_data, "subjects_dag") |>
    dplyr::left_join(
      attr(rc_data, "dag"),
      by = c(redcap_data_access_group = "unique_group_name")
    ) |>
    dplyr::select(
      tidyselect::all_of(id_var),
      site = "data_access_group_name"
    )

  tbl |>
    dplyr::left_join(sites) |>
    dplyr::relocate("site", .before = position)
}


#' Adds labels to a data frame using REDCap metadata.
#'
#' This function takes a data frame and applies variable labels derived from
#' the REDCap metadata column `field_label`.
#'
#' @param df A data frame to which the labels will be added.
#' @param metadata Either the metadata of a REDCap project or a `redcap_data` object imported by `ody_rc_import`. In the latter case, the metadata will be extracted from the `metadata` attribute. If NULL, the function will look for a `redcap_data` object in the global environment.
#' @param modify_names Logical. If TRUE, the function will modify the names of
#' the data frame instead of adding labels.
#'
#' @return A data frame with variable labels applied from the REDCap metadata.
#' @export
ody_rc_add_label <- function(
  df,
  metadata = NULL,
  modify_names = FALSE
) {
  if (is.null(metadata)) {
    if (!rlang::env_has(rlang::caller_env(), "redcap_data")) {
      stop("No redcap_data object found in the caller environment.")
    }
    metadata <- attr(
      rlang::env_get(rlang::caller_env(), "redcap_data"),
      "metadata"
    )
  } else if (!is.null(attr(metadata, "metadata"))) {
    metadata <- attr(metadata, "metadata")
  }

  var_names <- names(df)
  labels <-
    metadata |>
    dplyr::filter(
      .data[["field_name"]] %in% var_names,
      !is.na(.data[["field_label"]])
    ) |>
    dplyr::select("field_name", "field_label")

  # ¿Hay columnas auxiliares de checkbox?
  # Si es así, estas se etiquetan con el valor del checkbox que representan
  aux_cols_index <- stringr::str_detect(names(df), "___.+$")

  if (any(aux_cols_index)) {
    checkbox_var_names <- names(df)[aux_cols_index] |>
      stringr::str_remove("___.+$") |>
      unique()

    checkbox_metadata <-
      metadata |>
      dplyr::filter(.data[["field_name"]] %in% checkbox_var_names) |>
      dplyr::select(
        .data[["field_name"]],
        raw_dic = .data[["select_choices_or_calculations"]]
      )

    aux_labels <-
      purrr::pmap_df(
        checkbox_metadata,
        function(field_name, raw_dic) {
          dic <- process_raw_dic(raw_dic) |> eval()
          tibble::tibble(
            field_name = stringr::str_c(field_name, "___", dic),
            field_label = names(dic)
          )
        }
      ) |>
      dplyr::filter(.data[["field_name"]] %in% names(df))

    labels <- dplyr::bind_rows(labels, aux_labels)
  }

  if (modify_names) {
    names(df)[names(df) %in% labels$field_name] <- labels$field_label
  } else {
    lab_lang <- stringr::str_c(
      "list(",
      stringr::str_c(
        labels$field_name,
        " = '",
        labels$field_label,
        "'",
        collapse = ", "
      ),
      ")"
    ) |>
      str2lang()

    labelled::var_label(df) <- eval(lab_lang)
  }

  df
}

#' Get REDCap Metadata
#'
#' This function retrieves metadata from a RedCap project.
#'
#' @param token A REDCap API token. If NULL, the user will be prompted to enter it.
#' @param url The API URL for the REDCap instance. Defaults to \code{"https://redcap.vhio.net/redcap/api/"}.
#'
#' @return The metadata of the RedCap project.
#' @export
ody_rc_get_metadata <- function(
  token,
  url = "https://redcap.vhio.net/redcap/api/"
) {
  if (is.null(token)) {
    token <- rstudioapi::askForPassword(
      prompt = "Please enter a RedCap token:"
    )
  }

  extract_data("metadata", token, url)
}


#' Check availability of REDCap metadata types
#'
#' Query a REDCap API endpoint to determine which metadata types are available
#' for the given project token.
#'
#' @param token Character. REDCap API project token used to authenticate the
#'   request.
#' @param url Character. Base URL of the REDCap API. Defaults to
#'   \code{"https://redcap.vhio.net/redcap/api/"}.
#'
#' @details
#' The function checks the following metadata types: \code{metadata},
#' \code{project}, \code{instrument}, \code{event}, \code{formEventMapping},
#' and \code{arm}.
#'
#' @return A tibble with two columns:
#'   - \code{meta_info} (character): the metadata type name.
#'   - \code{is_available} (logical): \code{TRUE} if the metadata type appears
#'     available for the project, \code{FALSE} if not.
#'
#' @examples
#' \dontrun{
#' token <- "REDCAP_PROJECT_API_TOKEN"
#' # Query availability of metadata types for the project
#' ody_rc_check_metadata_availability(token)
#' }
#'
#' @export
ody_rc_check_metadata_availability <- function(
  token,
  url = "https://redcap.vhio.net/redcap/api/"
) {
  meta_names <- c(
    "metadata",
    "project",
    "instrument",
    "event",
    "formEventMapping",
    "arm"
  )
  is_available <- purrr::map_lgl(
    meta_names,
    ~ attr(extract_data(., token, url), "is_available")
  )

  tibble::tibble(
    meta_info = meta_names,
    is_available = is_available
  )
}


#' Report SAPs Across REDCap Projects
#'
#' This function reports all SAP values present across
#' multiple REDCap projects by querying their respective APIs using stored
#' tokens.
#'
#' @param projects_tbl A tibble containing project configuration with columns:
#'   \itemize{
#'     \item `title`: Project Title (for display purposes)
#'     \item `token_name`: Environment variable names storing REDCap API tokens
#'     \item `sap_name`: Field names in REDCap containing SAP values
#'   }
#'
#' @return A tibble with columns:
#'   \itemize{
#'     \item `SAP`: The SAP value found across projects
#'     \item One logical column per project (snake_case names): indicating
#'     presence of each SAP in that project
#'   }
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Retrieves API tokens from environment variables specified in
#'   `projects_tbl`
#'   \item Queries each REDCap project's API for SAP values
#'   \item Builds a boolean matrix indicating which SAPs exist in which projects
#'   \item Joins results across all projects by SAP value
#'   \item Cleans column names to snake_case format
#' }
#'
#' @note Requires environment variables to be set for all tokens in
#' `projects_tbl$token_name`.
#'   The REDCap API endpoint is fixed to "https://redcap.vhio.net/redcap/api/".
#'
#' @export
ody_rc_report_saps <- function(projects_tbl) {
  rlang::check_installed("janitor")

  projects_tbl <- janitor::clean_names(projects_tbl)

  tokens <- purrr::map_chr(projects_tbl$token_name, Sys.getenv)

  length_tokens <- purrr::map_int(tokens, nchar)

  if (any(length_tokens == 0)) {
    stop("Missing tokens")
  }

  all_patients_tbl <-
    tibble::tibble(
      title = projects_tbl$title,
      sap_values = purrr::map2(
        projects_tbl$sap_name,
        tokens,
        ~ get_single_field(
          .y,
          .x,
          "raw",
          "https://redcap.vhio.net/redcap/api/"
        )
      )
    )

  all_patients <-
    all_patients_tbl$sap_values |>
    purrr::reduce(union)

  purrr::map2(
    all_patients_tbl$title,
    all_patients_tbl$sap_values,
    ~ tibble::tibble(
      SAP = all_patients,
      "{.x}" := all_patients %in% .y
    )
  ) |>
    purrr::reduce(dplyr::full_join, by = "SAP") |>
    # janitor::clean_names() |>
    dplyr::mutate(
      SAP = as.character(.data$SAP),
      dplyr::across(
        dplyr::where(is.logical),
        ~ ifelse(., "Yes", "No") |> factor(levels = c("No", "Yes"))
      )
    )
}
