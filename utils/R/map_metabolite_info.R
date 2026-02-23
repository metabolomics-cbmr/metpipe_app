#' map_metabolite_info
#'
#' @param input_file A feature table in dataframe, xlsx or csv format. contains at least one
#'                   columns: metabolite name
#' @param name_col Position of the column containing metabolite names
#' @param sep Separator in input_file if it is csv format
#' @param db_file Database file to use for mapping metabolite info in csv format
#' @param db_sep Separator in db_file in csv format
#' @param path_output The path to store output .xlsx file
#'
#' @return A feature table with metabolite information
#' @importFrom magrittr %>%
#' @import dplyr stringi curl
#' @export
#' 
map_metabolite_info <- 
  function(input_file = NULL,
           name_col = 1,
           sep = ';',
           db_file = "utils/metabolomics_workbench_refmet_20260207.csv",
           db_sep = ',',
           path_output = NULL){
    
    if (is.null(input_file)) stop("input_file is required")
    if (is.data.frame(input_file)){
      raw <- input_file
    } else if (is.character(input_file) && grepl("\\.xlsx$", input_file, ignore.case = TRUE)) {
      raw <- readxl::read_excel(input_file)
    } else {
      raw <- read.table(input_file, header = TRUE, sep = sep, stringsAsFactors = FALSE)
    }

    # Resolve column index/name
    if (is.character(name_col)) {
      if (!name_col %in% names(raw)) stop("name_col not found in input_file")
      name_idx <- match(name_col, names(raw))
    } else {
      name_idx <- as.integer(name_col)
      if (name_idx < 1 || name_idx > ncol(raw)) stop("name_col index out of range")
    }

    # Preserve original columns; copy name for processing
    raw$Metabolite_name_original <- as.character(raw[[name_idx]])

    input_names <- raw$Metabolite_name_original
    input_names <- input_names[!is.na(input_names) & nzchar(trimws(input_names))]
    input_names <- unique(input_names)

    if (length(input_names) == 0) {
      output <- raw %>% select(-Metabolite_name_original)
      if (!is.null(path_output)) openxlsx::write.xlsx(output, file = paste0(path_output, "/feature_table_metabolite_info.xlsx"))
      return(output)
    }

    mets <- stringi::stri_join_list(list(input_names), sep="\n")
    h <- curl::new_handle()
    curl::handle_setform(h, metabolite_name = mets)

    req <- curl::curl_fetch_memory("https://www.metabolomicsworkbench.org/databases/refmet/name_to_refmet_new_min.php", handle = h)
    refmet <- tryCatch(
      read.table(text = rawToChar(req$content), header = TRUE, na.strings = c("-", ""), stringsAsFactors = FALSE, quote = "", comment.char = "", sep = "\t"),
      error = function(e) data.frame(Input.name = character(0), Standardized.name = character(0))
    )

    refmet <- unique(refmet)
    if (!"Input.name" %in% names(refmet)) refmet$Input.name <- NA_character_
    if (!"Standardized.name" %in% names(refmet)) refmet$Standardized.name <- NA_character_

    # Build output with standardized name fallback
    output <- raw %>%
      left_join(refmet, by = c("Metabolite_name_original" = "Input.name")) %>%
      mutate(
        Standardized.name = ifelse(is.na(Standardized.name) | Standardized.name == "", Metabolite_name_original, Standardized.name)
      ) %>%
      relocate(Standardized.name, .before = Metabolite_name_original)

    # Optional local db join if provided
    if (!is.null(db_file) && file.exists(db_file)) {
      db <- read.table(db_file, sep = db_sep, header = TRUE, stringsAsFactors = FALSE)
      if ("refmet_name" %in% names(db)) {
        output <- output %>% left_join(db, by = c("Standardized.name" = "refmet_name"))
      }
    }

    output <- output %>% select(-Metabolite_name_original)

    if (!is.null(path_output)){
      openxlsx::write.xlsx(output, file = paste0(path_output, "/feature_table_metabolite_info.xlsx"))
    }

    return(output)
  }
