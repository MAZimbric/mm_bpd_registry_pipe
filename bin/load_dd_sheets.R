## generalized function that loads datadirect output sheets, concatenates them 
## into one tibble, and identifies the data if desired
load_dd_sheets <- function(file_paths, mrn_file_path = NULL, identify = TRUE){
  raw_data <- tibble::tibble(.rows = 0)
  ### read in data
  for(index in seq_len(length(file_paths))){
    raw_data <- raw_data %>%
      dplyr::bind_rows(readr::read_csv(file = file_paths[index]))
  }
  
  if(identify){
    mrn_key <- readr::read_csv(file = mrn_file_path)
  ### convert to MRNs
    raw_data <- raw_data %>%
      dplyr::left_join(mrn_key) %>%
      dplyr::select(-PatientID) %>%
      dplyr::relocate(MRN)
  }
  
  return(raw_data)
}

## load sheets with the same name from Excel 
## (DataDirect names the first one "SheetName" and subsequent ones "SheetName (part n)")
## but no, of course it isn't that simple, there may be an ellision of part of the name
## so pass the sheet names into the function as a character vector. 
load_sheets <- function(file, sheet.names, pass){
  # load each sheet as an element of a list, then bind all the elements
  ##this code loads the sheets as a list of dataframe
  ## the \(x) makes this into an "anonymous function" to allow passing the vector
  sheet_list <- sheet.names %>%
    purrr::map(\(x) excel.link::xl.read.file(filename = file, 
                                             xl.sheet = x, 
                                             password = pass))
  ## bind the elements
  bound_frame <- dplyr::bind_rows(sheet_list, 
                                  .id = "dd_sheet") ## in case something goes wrong, identify sheet
  
  return(bound_frame)
}

## seems like we need to transform the data into multiple sheets if there are 
## too many rows

