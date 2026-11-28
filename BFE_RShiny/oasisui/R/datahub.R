### Data Hub for OasisUI ----
# Description: Set of R6 classes for managing files and files lists in OasisUI

# library(R6)
# library(oasisui)

### R6 Class for OasisUI Data Hub ----

#' DataHub
#'
#' @rdname DataHub
#'
#' @description R6 Class for OasisUI Data Hub.
#'
#' @docType class
#'
#' @return Object of \code{\link{R6Class}} with methods for Oasis files lists and Datatasets explorations.
#'
#' @format \code{\link{R6Class}} object.
#'
#' @section Arguments:
#' \describe{
#' \item{id}{Portfolio Id | Model Id | Analysis Id}
#' \item{type}{Identifier for Analysis Id: inputs | outputs}
#' \item{dataset_identifier}{Identifier:  file name for Analysis Id |  api call for Portfolio Id and Model Id}
#' }
#'
#' @section Methods:
#' \describe{
#'
#' GENERAL
#'
#' \item{\code{get_user_destdir()}}{return path of user specific foder}
#' \item{\code{oed_peril_codes()}}{return mapping of OED Peril names and codes.}
#'
#' LISTS
#'
#' > Portfolio
#' \item{\code{get_pf_data_list(id)}}{return list of portfolio source files}
#' \item{\code{invalidate_pf_data_list(id)}}{invalidate list of portfolio source files}
#' > Models
#' \item{\code{get_model_data_list(id)}}{return lists of model resources}
#' \item{\code{get_model_hazard_data_list(id)}}{return lists of model hazard resources}
#' > Analysis
#' \item{\code{get_ana_inputs_data_list(id)}}{return list of analysis inputs}
#' \item{\code{get_ana_outputs_data_list(id)}}{return list of analysis outputs}
#' \item{\code{invalidate_ana_inputs_data_list(id)}}{invalidate list of analysis inputs}
#' \item{\code{invalidate_ana_outputs_data_list(id)}}{invalidate list of analysis outputs}
#'
#' DATASETS
#'
#' > Portfolio
#' \item{\code{get_pf_dataset_content(id, dataset_identifier)}}{extract a source file (location/account...) content given a portfolio id}
#' \item{\code{invalidate_pf_dataset_content(id, dataset_identifier)}}{invalidate a source file (location/account...) content given a portfolio id}
#' \item{\code{get_pf_location_content(id)}}{extract location source file content given a portfolio id}
#' \item{\code{invalidate_pf_location_content(id)}}{invalidate a source file (location/account...) content given a portfolio id}
#' \item{\code{get_pf_dataset_header(id, dataset_identifier)}}{extract a source file (location/account...) header given a portfolio id}
#' \item{\code{invalidate_pf_dataset_header(id, dataset_identifier)}}{invalidate a source file (location/account...) header given a portfolio id}
#' \item{\code{get_pf_dataset_nrow(id, dataset_identifier)}}{extract a source file (location/account...) nrow given a portfolio id}
#' \item{\code{invalidate_pf_dataset_nrow(id, dataset_identifier)}}{invalidate a source file (location/account...) header given a portfolio id}
#' > Model
#' \item{\code{invalidate_model_resource_dataset_content(id)}}{invalidate model resource file given model id}
#' \item{\code{get_model_hazard_dataset_content(id)}}{extract model hazard resource file content given file id}
#' \item{\code{invalidate_model_hazard_dataset_content(id)}}{invalidate model hazard resource file content given file id}
#' > Analysis
#' \item{\code{get_ana_dataset_content(id, dataset_identifier, type)}}{extract a input/output file content given an analysis id}
#' \item{\code{invalidate_ana_dataset_content(id, dataset_identifier, type)}}{invalidate a input/output file content given an analysis id}
#' \item{\code{get_ana_inputs_dataset_content(id, dataset_identifier)}}{extract a inputs file content given an analysis id}
#' \item{\code{invalidate_ana_inputs_dataset_content(id,  dataset_identifier)}}{invalidate a inputs file content given an analysis id}
#' \item{\code{get_ana_outputs_dataset_content(id, dataset_identifier)}}{extract a outputs file content given an analysis id}
#' \item{\code{invalidate_ana_outputs_dataset_content(id,  dataset_identifier)}}{invalidate a outputs file content given an analysis id}
#' \item{\code{get_ana_dataset_header(id, type, dataset_identifier)}}{extract a inputs/outputs file nrow given an analysis id}
#' \item{\code{invalidate_ana_dataset_header(id, type, dataset_identifier)}}{invalidate a inputs/outputs file header given an analysis id}
#' \item{\code{get_ana_dataset_nrow(id, type, dataset_identifier)}}{extract a inputs/outputs file nrow given an analysis id}
#' \item{\code{invalidate_ana_dataset_nrow(id, type, dataset_identifier)}}{invalidate a inputs/outputs file nrow given an analysis id}
#' \item{\code{get_ana_dataset_size(id, type, dataset_identifier)}}{extract a inputs/outputs file size given an analysis id}
#' \item{\code{invalidate_ana_dataset_size(id, type, dataset_identifier)}}{invalidate a inputs/outputs file size given an analysis id}
#' \item{\code{get_ana_oed_summary_levels(id)}}{return list of valid oed summary levels for a given analysis}
#' \item{\code{invalidate_ana_oed_summay_levels(id)}}{invalidate list of valid oed summary levels for a given analysis}
#' \item{\code{get_ana_settings_content(id)}}{extract analysis settings content}
#' \item{\code{invalidate_ana_settings_content(id)}}{invalidate analysis settings content}
#' \item{\code{get_ana_validation_summary_content(id)}}{extract analysis validation summary content}
#' \item{\code{invalidate_ana_validation_summary_content(id)}}{invalidate analysis validation summary content}
#' > Write file
#' \item{\code{write_file()}}{Write data into a file file_towrite}
#' \item{\code{write_csv_file()}}{Write data into a file file_towrite}
#' \item{\code{write_parquet_file()}}{Write data into a file file_towrite}
#' \item{\code{write_txt_file()}}{Write data into a file file_towrite}
#' \item{\code{write_file_json()}}{Write data into a file file_towrite}
#' > Helper methods ----
#' \item{\code{get_analyses_tar(id, label, destdir = tempdir())}}{Extract input/output tar.}
#' \item{\code{get_analyses_inputs_tar(id, destdir = tempdir())}}{Extract input tar.}
#' \item{\code{get_analyses_outputs_tar(id, destdir = tempdir())}}{Extract output tar.}
#' > Return manipulated tables methods ----
#' # Portfolios
#' \item{\code{return_tbl_portfolioDetails(id)}}{Return dataframe of portfolio details.}
#' \item{\code{return_tbl_portfoliosData (name = "", Status, tbl_portfoliosDataNames)}}{Return data frame of portfolio data.}
#' # Models
#' \item{\code{return_tbl_modelsData(supplier_id = "", tbl_modelsDataNames)}}{Return data frame of models.}
#' \item{\code{return_tbl_modelData(id)}}{Return data frame of model data.}
#' # Analyses
#' \item{\code{return_analyses_input_file_wicons_df(id, Status)}}{Return analysis table with icons.}
#' \item{\code{return_tbl_analysesData_nice(tbl_analysesData, admin_mode, Status, tbl_modelsDataNames, tbl_portfoliosDataNames, tbl_analysesDataNames)}}{Return analysis table prettified.}
#' \item{\code{return_tbl_analysesData(name = "", Status, tbl_analysesDataNames)}}{Return dataframe of analyses.}
#' }
#'
#' @section Usage:
#' \preformatted{data_hub <- DataHub$new()
#' data_hub$get_pf_data_list(id)
#' }
#'
#' @importFrom R6 R6Class
#' @importFrom utils untar
#' @importFrom stats setNames
#' @importFrom dplyr bind_rows
#' @importFrom dplyr mutate
#' @importFrom dplyr case_when
#' @importFrom dplyr rename
#' @importFrom dplyr left_join
#' @importFrom dplyr sym
#' @importFrom dplyr arrange
#' @importFrom dplyr desc
#' @importFrom dplyr select
#' @importFrom dplyr contains
#' @importFrom dplyr desc
#' @importFrom dplyr filter
#' @importFrom httr content
#' @importFrom tidyr unite
#' @importFrom tidyr separate
#' @importFrom tidyr spread
#' @importFrom tidyr gather
#' @importFrom arrow read_parquet
#' @importFrom readr write_file
#' @importFrom readr read_csv
#' @importFrom utils unzip
#' @importFrom geojsonio geojson_read
#'
#' @export

DataHub <- R6Class(
  "DataHub",
  # Private ----
  private = list(
    user = "",  # string identifying the user
    user_destdir = "",  # user specific destdir
    oasisapi = NULL  # oasisapi as stored in session$userData$oasisapi
  ),
  public = list(
    # Initialize ----
    initialize = function(user, destdir = tempdir(), oasisapi) {
      private$user <- user
      private$user_destdir <- file.path(destdir)
      # if (dir.exists(private$user_destdir)) stop()
      dir.create(private$user_destdir, showWarnings = FALSE, recursive = TRUE)
      private$oasisapi <- oasisapi
    },
    # Terminate ----
    terminate = function() {
      unlink(private$user_destdir, TRUE)
    },
    # GENERAL ----
    get_user_destdir = function() {
      private$user_destdir
    },
    get_oed_peril_codes_mapping = function() {
      oed_perils_codes_mapping <- content(private$oasisapi$api_basic_query(query_path = "oed_peril_codes", query_method = "GET")$result)
      oed_perils_codes_mapping$peril_codes
    },
    # LISTS ----
    # > Portfolio ----
    # return list of portfolio source files
    get_pf_data_list = function(id, ...) {
      data_list <- self$return_tbl_portfolioDetails(id) # assuming id !is.null(id) && id != "" && id != -1 && !is.na(id)
      data_list
    },
    # invalidate list of portfolio source files
    invalidate_pf_data_list = function(id, ...) {
      invisible()
    },
    # > Models -----
    get_model_data_list = function(id, ...) {
      full_lst <- content(private$oasisapi$api_get_query(query_path = paste("models", id,"data_files", sep = "/"))$result)
      full_lst
    },
    get_model_hazard_data_list = function(id, ...) {
      full_lst <- self$get_model_data_list(id)
      # remove nulls
      non_null_full_lst <- lapply(full_lst, Filter, f = Negate(is.null))
      non_null_full_lst <- Filter(Negate(is.null), non_null_full_lst)
      if (length(non_null_full_lst) > 0) {
        full_data_df <- lapply(seq(length(non_null_full_lst)), function(i){
          non_null_full_lst[[i]] %>%
            as.data.frame(stringsAsFactors = FALSE)
        })
        if (!is.null(full_data_df)) {
          full_data_df <- full_data_df %>%
            bind_rows()
          # hazard files are recognized by the extension
          hazard_data_df <- full_data_df %>%
            filter( grepl("geojson", filename))
        }
        hazard_data_df
      } else {
        NULL
      }
    },
    # > Analysis ----
    # return list of analysis resources
    get_ana_inputs_data_list = function(id, ...) {
      tarfile <- self$get_analyses_inputs_tar(id,  destdir = private$user_destdir)
      data_list <- untar_list(tarfile)
      if (length(data_list) > 0) {
        data_list <- data_list %>%
          as.data.frame() %>%
          setNames("files")
      } else {
        data_list <- NULL
      }
      data_list
    },
    get_ana_outputs_data_list = function(id, ...) {
      tarfile <- self$get_analyses_outputs_tar(id, destdir =  private$user_destdir)
      data_list <- NULL
      if (file.exists(tarfile)) {
        data_list <- untar_list(tarfile, to_strip = "output")
        if (length(data_list) > 0) {
          analysis_settings <- self$get_ana_settings_content(id)
          # one row per file and report: an ORD ept file holds several reports (#339)
          data_list <- do.call(rbind.data.frame,
                               lapply(as.character(data_list),
                                      .addDescription, analysis_settings))
        }
      }
      data_list
    },
    # invalidate list of analysis resources
    invalidate_ana_inputs_data_list = function(id, ...) {
      invisible()
    },
    invalidate_ana_outputs_data_list = function(id, ...) {
      invisible()
    },

    # DATASETS ----
    # > PORTFOLIO METHODS ----
    # extract a source file (location/account...) content given a portfolio id
    # dataset_identifier is location/account/reinsurance_info/reinsurance_source
    # If file does not exist, returns df details: Not Found
    get_pf_dataset_content = function(id, dataset_identifier, ...) {
      dataset_res <- private$oasisapi$api_get_query(paste("portfolios", id, dataset_identifier, sep = "/"))$result
      # check if file has the parquet extension (i.e. is not csv). If yes, process differently then csv
      if (!grepl("csv", dataset_res[3]$headers$`content-type`)) {
        if (grepl("zip", dataset_res[3]$headers$`content-type`)) {
          path_zipfile <- tempfile(tmpdir = private$user_destdir, fileext = ".zipp")
          # do not use "zip" as the extension above because base' open() function used inside readr::write_file() will fail
          # on an attempt to unzip() the file...
          readr::write_file(content(dataset_res), path_zipfile)
          destdir <- file.path(private$user_destdir, "unzip")
          utils::unzip(path_zipfile, exdir = destdir)
          pf_sourcefile <- file.path(destdir, list.files(destdir)[1])  # should be just a single file inside
          # NOTE: `read_csv` below is going to print "Column specification" with the cols(...) specs to the console!
          dataset_content <- readr::read_csv(pf_sourcefile)
        } else {
          # parquet
          dataset_content <- read_parquet(content(dataset_res))
        }
      } else {
        # NOTE: the call to `content` below is going to print (via readr) "Column specification" with the cols(...) specs to the console!
        dataset_content <- content(dataset_res)
      }

      if (is.null(names(dataset_content))) {
        if (class(dataset_content) == "raw") {
          dataset_content <- as.data.frame(dataset_content)
          colnames(dataset_content) <- dataset_content[1, ]
        } else {
          dataset_content <- strsplit(dataset_content, split = "\n") %>%
            as.data.frame(stringsAsFactors = FALSE)
          colnames(dataset_content) <- dataset_content[1, ]
        }
      } else {
        dataset_content <- bind_rows(dataset_content) %>%
          as.data.frame()
      }
      dataset_content
    },
    # invalidate a source file (location/account...) content given a portfolio id
    # dataset_identifier is location/account/reinsurance_info/reinsurance_source
    invalidate_pf_dataset_content = function(id, dataset_identifier, ...) {
      self$invalidate_pf_dataset_header(id, dataset_identifier, ...)
      self$invalidate_pf_dataset_nrow(id, dataset_identifier, ...)
      invisible()
    },
    # extract location source file content given a portfolio id
    get_pf_location_content = function(id, ...) {
      dataset_content <- self$get_pf_dataset_content(id, dataset_identifier = "location_file", ...)
      dataset_content
    },
    # invalidate a source file (location/account...) content given a portfolio id
    # dataset_identifier is location/account/reinsurance_info/reinsurance_source
    invalidate_pf_location_content = function(id, dataset_identifier, ...) {
      invisible()
    },
    # extract a source file (location/account...) header given a portfolio id
    get_pf_dataset_header = function(id, dataset_identifier, ...) {
      dataset_content <- self$get_pf_dataset_content(id, dataset_identifier, ...)
      dataset_header <- names(dataset_content)
      dataset_header
    },
    # invalidate a source file (location/account...) header given a portfolio id
    invalidate_pf_dataset_header = function(id, dataset_identifier, ...) {
      invisible()
    },
    # extract a source file (location/account...) nrow given a portfolio id
    get_pf_dataset_nrow = function(id, dataset_identifier, ...) {
      dataset_content <- self$get_pf_dataset_content(id, dataset_identifier, ...)
      dataset_nrow <- nrow(dataset_content)
      dataset_nrow
    },
    # invalidate a source file (location/account...) header given a portfolio id
    invalidate_pf_dataset_nrow = function(id, dataset_identifier, ...) {
      invisible()
    },

    # > MODEL METHODS ----
    # invalidate model resource file given model id
    invalidate_model_resource_dataset_content = function(id, ...) {
      invisible()
    },
    # extract model hazard resource file given model id
    get_model_hazard_dataset_content = function(id, filename, ...) {
      mapfile_content <- NULL
      if (!is.null(id)) {
        mapfile <- private$oasisapi$api_return_query_res(query_path = paste("data_files", id, "content", sep = "/"), query_method = "GET")
        path_mapfile <- file.path(private$user_destdir, filename)
        readr::write_file(mapfile, path_mapfile)
        mapfile_content <- geojsonio::geojson_read(path_mapfile, what = "sp")
      }
      mapfile_content
    },
    # invalidate model hazard resource file given model id
    invalidate_model_hazard_dataset_content = function(id,  ...) {
      invisible()
    },

    # > ANALYSIS METHODS ----
    # extract a input/output file given an analysis id
    get_ana_dataset_content = function(id, dataset_identifier, type = "", ...) {
      if (type == "input") {
        dataset_content <- self$get_ana_inputs_dataset_content(id, dataset_identifier)
      } else if (type == "output") {
        dataset_content <- self$get_ana_outputs_dataset_content(id, dataset_identifier)
      } else {
        query_response <- private$oasisapi$api_get_query(query_path = paste("analyses", id, dataset_identifier,  sep = "/"))
        dataset_content <- content(query_response$result)
      }
      dataset_content
    },
    # invalidate a input/output file given an analysis id
    invalidate_ana_dataset_content = function(id, dataset_identifier, type, ...) {
      self$invalidate_ana_dataset_header(id, dataset_identifier, type, ...)
      self$invalidate_ana_dataset_row(id, dataset_identifier, type, ...)
      invisible()
    },
    # extract a inputs file content given an analysis id
    get_ana_inputs_dataset_content = function(id, dataset_identifier, ...) {
      tarfile <- self$get_analyses_inputs_tar(id, destdir =  private$user_destdir)
      dataset_content <- NULL
      if (file.exists(tarfile)) {
        dataset_content <- read_file_from_tar(tarfile, dataset_identifier, destdir =  private$user_destdir)
      }
      dataset_content
    },
    # invalidate a inputs file content given an analysis id
    invalidate_ana_inputs_dataset_content = function(id, dataset_identifier, ...) {
      self$invalidate_ana_dataset_header(id, dataset_identifier, type = "input", ...)
      self$invalidate_ana_dataset_row(id, dataset_identifier, type = "input", ...)
      invisible()
    },
    # extract a outputs file content given an analysis id
    # report: dashboard report to read from the file; ORD files are then converted to the
    # ktools-style columns of that report (see ord_as_legacy)
    get_ana_outputs_dataset_content = function(id, dataset_identifier, report = NULL, ...) {
      tarfile <- self$get_analyses_outputs_tar(id, destdir =  private$user_destdir)
      # necessary step because outputs comes with subfolder
      dataset_identifier <- file.path("output", dataset_identifier)
      dataset_content <- NULL
      if (file.exists(tarfile)) {
        dataset_content <- read_file_from_tar(tarfile, dataset_identifier, destdir =  private$user_destdir)
      }
      ord_as_legacy(dataset_content, report)
    },
    # invalidate a outputs file content given an analysis id
    invalidate_ana_outputs_dataset_content = function(id, dataset_identifier, ...) {
      self$invalidate_ana_dataset_header(id, dataset_identifier, type = "output", ...)
      self$invalidate_ana_dataset_row(id, dataset_identifier, type = "output", ...)
      invisible()
    },
    # extract a inputs/outputs file header given an analysis id
    get_ana_dataset_header = function(id, type, dataset_identifier, ...) {
      tarfile <- self$get_analyses_tar(id, label = type, destdir =  private$user_destdir)
      # necessary step because outputs comes with subfolder
      if (any(grepl(paste0(type, "/"),  untar(tarfile, list = TRUE)))) {
        dataset_identifier <- file.path(type, dataset_identifier)
      }
      dataset_header <- read_file_from_tar(tarfile, dataset_identifier, nrows = 1, destdir = private$user_destdir) %>%
        names()
      dataset_header
    },
    # invalidate a inputs/outputs file header given an analysis id
    invalidate_ana_dataset_header = function(id, type, dataset_identifier, ...) {
      invisible()
    },
    # extract a inputs/outputs file nrow given an analysis id
    get_ana_dataset_nrow = function(id, type, dataset_identifier, ...) {
      destdir <- private$user_destdir
      tarfile <- self$get_analyses_tar(id, label = type, destdir = destdir)
      if (any(grepl(paste0(type, "/"),  untar(tarfile, list = TRUE)))) {
        dataset_identifier <- file.path(type, dataset_identifier)
      }
      untar(tarfile, files = dataset_identifier, exdir = destdir)
      dataset_nrow <- read.table(pipe(paste0("wc -l ", file.path(destdir, dataset_identifier))))[[1]] - 1 # Remove header
      file.remove(file.path(destdir, dataset_identifier))
      dataset_nrow
    },
    # invalidate a inputs/outputs file nrow given an analysis id
    invalidate_ana_dataset_nrow = function(id, type, dataset_identifier, ...) {
      invisible()
    },
    # extract a inputs/outputs file size given an analysis id
    get_ana_dataset_size = function(id, type, dataset_identifier,...) {
      destdir <- private$user_destdir
      tarfile <- self$get_analyses_tar(id, label = type, destdir = destdir)
      if (any(grepl(paste0(type, "/"),  untar(tarfile, list = TRUE)))) {
        dataset_identifier <- file.path(type, dataset_identifier)
      }
      untar(tarfile, files = dataset_identifier, exdir = destdir)
      dataset_size <- file.size(file.path(destdir, dataset_identifier))
      file.remove(file.path(destdir, dataset_identifier))
      dataset_size
    },
    # invalidate a inputs/outputs file size given an analysis id
    invalidate_ana_dataset_size = function(id, type, dataset_identifier, ...) {
      invisible()
    },
    # extract oed summary levels relevant for current analysis
    get_ana_oed_summary_levels = function(id) {
      oed_fields_ana_content <- content(private$oasisapi$api_get_query(query_path = paste("analyses", id,
                                                                                          "summary_levels_file",  sep = "/"))$result)
      oed_fields <- oed_fields_ana_content %>%
        unlist() %>%
        as.data.frame(stringsAsFactors = FALSE) %>%
        setNames("description") %>%
        mutate(jsonnames = rownames(.)) %>%
        separate(col = jsonnames, into = c("perspective", "status", "oed_field"), sep = "\\.")
      oed_fields
    },
    # invalidate oed summary levels relevant for current analysis
    invalidate_ana_oed_summay_levels = function(id, ...) {
      invisible()
    },
    # extract analysis settings content
    get_ana_settings_content = function(id,  ...) {
      dataset_content <- private$oasisapi$api_get_query(query_path = paste("analyses", id, "settings",  sep = "/"))
      content(dataset_content$result)
    },
    # invalidate analysis settings content
    invalidate_ana_settings_content = function(id, ...) {
      invisible()
    },
    # extract analysis validation summary content
    get_ana_validation_summary_content = function(id,  ...) {
      query_response <- private$oasisapi$api_get_query(query_path = paste("analyses", id, "lookup_validation_file",  sep = "/"))
      json_lst <- content(query_response$result)
      dataset_content <- NULL
      if (!is.null(json_lst)) {
        dataset_content <- unlist(json_lst) %>%
          as.data.frame(stringsAsFactors = FALSE)  %>%
          setNames("vals") %>%
          mutate(rowname = rownames(.)) %>%
          # handle new API format where peril data is nested under "peril_id" key
          mutate(rowname = sub("^peril_id\\.", "", rowname)) %>%
          # filter out _by_coverage sub-keys (4+ dot-separated parts)
          filter(!grepl("^([^.]+\\.){3}", rowname)) %>%
          # below is expected to throw a warning since type2 breakdown will be missing for some items (types):
          # Warning: Expected 4 pieces. Missing pieces filled with `NA` in xx rows ...
          separate(col = rowname, into = c("peril", "key", "type", "type2"), sep = "\\.") %>%
          mutate(type2 = case_when(
            is.na(type2) ~ "",
            TRUE ~ paste0(": ", type2)
          )) %>%
          unite("type", c("type", "type2"), sep = "") %>%
          mutate(type = gsub(pattern = "_", replacement = " ", type)) %>%
          spread(key, 1, convert = TRUE)
      }
      dataset_content
    },
    # get lookup (keys) errors file
    get_ana_errors_summary_content = function(id,  ...) {
      query_response <- private$oasisapi$api_get_query(query_path = paste("analyses", id, "lookup_errors_file",  sep = "/"))
      content(query_response$result)
    },
    # get lookup success file
    get_ana_success_summary_content = function(id,  ...) {
      query_response <- private$oasisapi$api_get_query(query_path = paste("analyses", id, "lookup_success_file",  sep = "/"))
      content(query_response$result)
    },
    # invalidate analysis validation summary content
    invalidate_ana_validation_summary_content = function(id, dataset_identifier, type, ...) {
      self$invalidate_ana_dataset_header(id, dataset_identifier, type, ...)
      self$invalidate_ana_dataset_row(id, dataset_identifier, type, ...)
    },
    # > Write file ----
    write_file = function(data, dataset_identifier, file_towrite = NULL, ...) {
      fs <- writefile(data, dataset_identifier, destdir = private$user_destdir, file_towrite)
      fs
    },
    write_csv_file = function(data, dataset_identifier, file_towrite = NULL, ...) {
      fs <- writeCsv(data, dataset_identifier, destdir = private$user_destdir, file_towrite)
      fs
    },
    write_parquet_file = function(data, dataset_identifier, file_towrite = NULL, ...) {
      fs <- writeParquet(data, dataset_identifier, destdir = private$user_destdir, file_towrite)
      fs
    },
    write_txt_file = function(data, dataset_identifier, file_towrite = NULL, ...) {
      fs <- writeTxt(data, dataset_identifier, destdir = private$user_destdir, file_towrite)
      fs
    },
    write_file_json = function(data, dataset_identifier, file_towrite = NULL, ...) {
      fs <- writefileJSON(data, dataset_identifier, destdir = private$user_destdir, file_towrite)
      fs
    },
    # > Helper methods ----
    get_analyses_tar = function(id, label, destdir = tempdir()) {
      dest <- tempfile(tmpdir = destdir, fileext = ".tar")
      response <- private$oasisapi$api_get_analyses_tar(id, paste0(label, "_file"), dest)
      dest
    },
    get_analyses_inputs_tar = function(id, destdir = tempdir()) {
      self$get_analyses_tar(id, label = "input", destdir)
    },
    get_analyses_outputs_tar = function(id, destdir = tempdir()) {
      self$get_analyses_tar(id, label = "output", destdir)
    },
    # > Return manipulated tables methods ----
    # Portfolios
    return_tbl_portfolioDetails = function(id) {
      tbl_portfolioDetails <- private$oasisapi$return_df(paste("portfolios", id,  sep = "/"))
      if (!is.null(tbl_portfolioDetails) && is.null(tbl_portfolioDetails$detail)) {
        tbl_portfolioDetails <- tbl_portfolioDetails %>%
          select(contains("file")) %>%
          as.data.frame()
        # reshape df
        tbl_portfolioDetails <- gather(tbl_portfolioDetails,  key = "files", value = "name") %>%
          as.data.frame()
      }
      tbl_portfolioDetails
    },
    return_tbl_portfoliosData = function(name = "", Status, tbl_portfoliosDataNames) {
      tbl_portfoliosData <-  private$oasisapi$return_df("portfolios",  api_param = list(name = name))
      if (!is.null(tbl_portfoliosData) && nrow(tbl_portfoliosData) > 0 && is.null(tbl_portfoliosData$detail)) {
        tbl_portfoliosData <- cbind(tbl_portfoliosData, data.frame(status = ifelse(tbl_portfoliosData$location_file == "Not Available", Status$Processing, Status$Completed)))
        tbl_portfoliosData <- convert_created_modified(tbl_portfoliosData)
        tbl_portfoliosDetailsStatus <- tbl_portfoliosData  %>%
          select(-contains("file") ) %>%
          arrange(desc(!! sym(tbl_portfoliosDataNames$id))) %>%
          as.data.frame()
      } else {
        tbl_portfoliosDetailsStatus <- NULL
      }
      tbl_portfoliosDetailsStatus
    },
    # Models
    return_tbl_modelsData = function(supplier_id = "", tbl_modelsDataNames) {
      # tbl_modelsData <-  private$oasisapi$return_df(query_path = "models", api_param = list(`supplier_id` = supplier_id))
      content_lst <- content(private$oasisapi$api_query(
        query_path = "models",
        query_list = list(`supplier_id` = supplier_id),
        query_method = "GET"
      )$result)
      .flattenItem <- function(x) {
        if (is.list(x)) {
          paste(unlist(x), collapse = ",")
        } else  if (length(x) == 0) {
          "Not Available"
        } else {
          x
        }
      }
      content_lst <- lapply(content_lst, function(x) {lapply(x, .flattenItem)})
      tbl_modelsData <- as.data.frame(bind_rows(content_lst))

      if (!is.null(tbl_modelsData) && nrow(tbl_modelsData) > 0 && is.null(tbl_modelsData$detail)) {
        tbl_modelsData <- convert_created_modified(tbl_modelsData)
        tbl_modelsData <- tbl_modelsData %>%
          arrange(desc(!! sym(tbl_modelsDataNames$id)))
      } else {
        tbl_modelsData <- NULL
      }
      tbl_modelsData
    },
    return_tbl_modelData = function(id) {
      tbl_modelData <- private$oasisapi$return_df(paste("models", id,  sep = "/"))
      if (!is.null(tbl_modelData) && nrow(tbl_modelData) > 0 && is.null(tbl_modelData$detail)) {
        tbl_modelData <- convert_created_modified(tbl_modelData)
      } else {
        tbl_modelData <- NULL
      }
      tbl_modelData
    },
    # Analyses
    return_analyses_input_file_wicons_df = function(id, Status) {
      status_code_notfound <- 404
      analyses_input_file_df <- self$get_ana_inputs_data_list(id) %>%
        mutate(status = status_code_notfound) %>%
        as.data.frame()
      if (nrow(analyses_input_file_df) > 0) {
        analyses_input_file_df$status <- sapply(analyses_input_file_df$files, function(fname) {
          size <- self$get_ana_dataset_size(id, type = "input", dataset_identifier = fname)
          if (is.na(size)) {
            status <- Status$Processing
          } else if (size == 0) {
            status <- Status$Failed
          } else {
            status <- Status$Completed
          }
          status
        })
      } else {
        analyses_input_file_df <- NULL
      }
      analyses_input_file_df
    },
    return_tbl_analysesData_nice = function(tbl_analysesData, admin_mode, Status,
                                            tbl_modelsDataNames, tbl_portfoliosDataNames, tbl_analysesDataNames) {
      # fetch model data to merge in table
      tbl_modelsData <- self$return_tbl_modelsData(tbl_modelsDataNames = tbl_modelsDataNames) %>%
        mutate(supplier = !! sym(tbl_modelsDataNames$supplier_id)) %>%
        select(!! sym(tbl_modelsDataNames$id), !! sym(tbl_modelsDataNames$model_id), supplier, !! sym(tbl_modelsDataNames$version_id))
      # fetch portfolio data to merge in table
      tbl_portfoliosData <-self$return_tbl_portfoliosData(Status = Status, tbl_portfoliosDataNames = tbl_portfoliosDataNames) %>%
        select(!! sym(tbl_portfoliosDataNames$id), !! sym(tbl_portfoliosDataNames$name)) %>%
        rename("portfolio_name" = tbl_portfoliosDataNames$name)
      tbl_analysesData <- tbl_analysesData %>%
        left_join(tbl_modelsData, by = c("model" = "id")) %>%
        unite("model_version", c(tbl_modelsDataNames$model_id, tbl_modelsDataNames$version_id), sep = ", version ") %>%
        left_join(tbl_portfoliosData, by = c("portfolio" = "id"))
      if (admin_mode == "admin") {
        tbl_analysesData <- tbl_analysesData %>%
          select(!! sym(tbl_analysesDataNames$id),
                 !! sym(tbl_analysesDataNames$name),
                 !! sym(tbl_analysesDataNames$portfolio),
                 portfolio_name,
                 !! sym(tbl_analysesDataNames$model),
                 model_version,
                 supplier,
                 !! sym(tbl_analysesDataNames$created),
                 !! sym(tbl_analysesDataNames$modified),
                 !! sym(tbl_analysesDataNames$task_started),
                 !! sym(tbl_analysesDataNames$task_finished),
                 !! sym(tbl_analysesDataNames$status_detailed),
                 !! sym(tbl_analysesDataNames$status)) %>%
          rename("portfolio_id" = tbl_analysesDataNames$portfolio) %>%
          rename("model_id" = tbl_analysesDataNames$model)
      } else {
        tbl_analysesData <- tbl_analysesData %>%
          select(!! sym(tbl_analysesDataNames$id),
                 !! sym(tbl_analysesDataNames$name),
                 portfolio_name,
                 model_version,
                 supplier,
                 !! sym(tbl_analysesDataNames$created),
                 !! sym(tbl_analysesDataNames$modified),
                 !! sym(tbl_analysesDataNames$status_detailed),
                 !! sym(tbl_analysesDataNames$status))
      }
      tbl_analysesData <- tbl_analysesData %>%
        capitalize_names_df()
      tbl_analysesData
    },
    return_tbl_analysesData = function(name = "", Status, tbl_analysesDataNames) {
      tbl_analysesData <- private$oasisapi$return_df("analyses", list(name = name))
      if (!is.null(tbl_analysesData) && nrow(tbl_analysesData) > 0 && is.null(tbl_analysesData$status_detailed)) {
        tbl_analysesData <- tbl_analysesData %>%
          select(-contains("file")) %>%
          as.data.frame()
        tbl_analysesData <- convert_created_modified(tbl_analysesData)
        tbl_analysesData <- tbl_analysesData %>%
          mutate(status_detailed = tolower(gsub(pattern = "_", " ", tbl_analysesData[, tbl_analysesDataNames$status]))) %>%
          arrange(desc(!! sym(tbl_analysesDataNames$id))) %>%
          .addIcons(Status = Status) %>%
          select(c(!! sym(tbl_analysesDataNames$id), !! sym(tbl_analysesDataNames$name),
                   !! sym(tbl_analysesDataNames$portfolio), !! sym(tbl_analysesDataNames$model),
                   !! sym(tbl_analysesDataNames$modified), !! sym(tbl_analysesDataNames$created),
                   !! sym(tbl_analysesDataNames$task_started), !! sym(tbl_analysesDataNames$task_finished),
                   !! sym(tbl_analysesDataNames$status_detailed), !! sym(tbl_analysesDataNames$status)))
      } else {
        tbl_analysesData <- NULL
      }
      tbl_analysesData
    },
    # return data files filtered by name
    return_tbl_dataFiles = function(name) {
      tbl_dataFiles <- private$oasisapi$return_df("data_files",  api_param = list(filename = name))
      if (!is.null(tbl_dataFiles) && nrow(tbl_dataFiles) > 0) {
        # no action needed
        # print(tbl_dataFiles)
      } else {
        tbl_dataFiles <- NULL
      }
      tbl_dataFiles
    }
  )
)

# Helper functions -----
# Add description fields to output files
# REF: can be improved as analysis settings structure changed. Also check mapping objects
.addDescription <- function(x, analysis_settings) {
  x <- as.character(x)
  stem <- strsplit(basename(x), split = "[.]")[[1]][1]

  if (startsWith(stem, "analysis")) {
    # the analysis settings json has been added to the output files although it doesn't follow the naming convention used thus far.
    return(data.frame("files" = x, "perspective" = "analysis", "summary_level" = "Analysis",
                      "report" = "Analysis Settings", stringsAsFactors = FALSE))
  }
  parsed <- parse_output_filename(x)
  summaries <- analysis_settings[[paste0(parsed$perspective, "_summaries")]]
  summary <- NULL
  if (!is.na(parsed$summary_set) && length(summaries) > 0) {
    # find the summary by id, falling back on its position for settings without ids
    ids <- vapply(summaries, function(s) if (is.null(s$id)) NA_integer_ else as.integer(s$id), integer(1))
    s_idx <- match(parsed$summary_set, ids)
    if (is.na(s_idx) && parsed$summary_set <= length(summaries)) s_idx <- parsed$summary_set
    if (!is.na(s_idx)) summary <- summaries[[s_idx]]
  }
  g_oed <- summary[["oed_fields"]]
  if (length(g_oed) == 0) {
    g_oed <- "All Risks"
  } else {
    g_oed <- unlist(g_oed)
  }

  reports <- if (is.na(parsed$table)) character(0) else ord_file_reports(parsed$table, summary[["ord_output"]])
  if (length(reports) == 0) {
    # ktools-style file names, e.g. gul_S1_leccalc_full_uncertainty_aep.csv
    reports <- if (is.na(parsed$table)) NULL else reportToVar()[[parsed$table]]
    if (is.null(reports))
      reports <- "Summary Info"
  }
  data.frame("files" = x, "perspective" = parsed$perspective, "summary_level" = toString(g_oed),
             "report" = reports, stringsAsFactors = FALSE)
}

.addIcons <- function(df, Status) {
  StatusGood <- "RUN_COMPLETED"
  StatusBad <- c("INPUTS_GENERATION_ERROR", "RUN_ERROR", NA_character_)
  StatusAvailable <- "READY"
  # replace status in df
  if (!is.null(df)) {
    logMessage(paste0("replacing icons"))
    df <- df %>%
      mutate(status = case_when(status %in% StatusGood ~ Status$Completed,
                                status %in% StatusBad ~ Status$Failed,
                                status %in% StatusAvailable ~ Status$Ready,
                                status %notin% c(StatusBad, StatusGood, StatusAvailable) ~ Status$Processing)) %>%
      as.data.frame()
  }
  df
}
