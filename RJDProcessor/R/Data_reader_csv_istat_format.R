# Definition of S4 class
setClass("Data_reader_csv_istat_format",
         slots = list(
           input_source     = "ANY",
           read_data        = "function",
           ...              = "ANY"
         ))


#' Get the data from a Data_reader_csv_istat_format
#'
#' This function returns the data from the input_source of the object.
#'
#' @return data in form of numeric matrix, with rownames = dates (in string format, YYYYqMM) and colnames = time series names (string)
#' @examples
#' input_data_file_name <- system.file("extdata","SITIC-TUR/grezziTUR.csv", package = "RJDProcessor")
#' input_data_reader    <- Data_reader_csv_istat_format(input_source = input_data_file_name)
#' input_data_reader@read_data()
#' @export
setMethod ("read_data", signature("Data_reader_csv_istat_format"),
          function(object, ...) {

              # Read the data from the file whose name is specified by file_name_with_path
              # Import CSV file
              data <- read.csv(object@input_source, header = FALSE, sep = ";", dec = ",", quote = "")

              # Removes "" from colnames and from values
              names(data) <- gsub("\"", "", names(data))
              data[] <- lapply(data, function(x) gsub("\"", "", x))

              # Dates in ISTAT format "AAAAqNN". NN is:
              #  - the month (1..12) for monthly series;
              #  - the quarter (1..4) or the first month of the quarter (01, 04, 07, 10) for quarterly series.
              # Frequency and period are detected from ALL the dates (before: only from the first two, so with
              # quarters numbered 1..4 quarterly series were read as monthly).
              # Row names are returned as the first day of the period ("AAAA-MM-01", for quarters MM = 01, 04, 07, 10),
              # so that the frequency (1 or 3 months between dates) is unambiguous for the functions that use them.
              date_strings <- trimws(data[[1]][-1])
              if (!all(grepl("^[0-9]{4}q[0-9]{1,2}$", date_strings))) {
                bad <- date_strings[!grepl("^[0-9]{4}q[0-9]{1,2}$", date_strings)][1]
                stop("Data_reader_csv_istat_format: date not in AAAAqNN format: '", bad, "'")
              }
              years <- as.integer(sub("q.*$", "", date_strings))
              nums  <- as.integer(sub("^[0-9]{4}q", "", date_strings))
              same_year <- which(diff(years) == 0)
              step <- if (length(same_year) > 0) nums[same_year[1] + 1] - nums[same_year[1]] else NA
              if (!is.na(step) && step == 3) {
                months <- nums                      # quarterly, first month of the quarter (1, 4, 7, 10)
              } else if (!is.na(step) && step == 1 && max(nums) <= 4) {
                months <- 3 * (nums - 1) + 1        # quarterly, quarters numbered 1..4
              } else if (!is.na(step) && step == 1 && max(nums) <= 12) {
                months <- nums                      # monthly
              } else {
                stop("Data_reader_csv_istat_format: frequency not detectable from the dates (step ", step, ")")
              }
              period_step <- ifelse(!is.na(step) && step == 1 && max(nums) > 4, 1, 3)
              idx <- years * 12 + months
              if (any(diff(idx) != period_step)) {
                k <- which(diff(idx) != period_step)[1]
                stop("Data_reader_csv_istat_format: dates not consecutive: ", date_strings[k], " -> ", date_strings[k + 1])
              }
              timestamps <- as.Date(sprintf("%04d-%02d-01", years, months))
              timestamps <- c(as.Date(NA), timestamps)   # placeholder for the header row, removed below

              # Removes NA value that is the name of the column of the dates
              timestamps   <- timestamps[-1]
              # Remove dates column
              data <- data[,-1]

              series_names <-unlist(as.list(data[1,]))
              # Removes names row
              data <- data[-1,]


              # Creates an mts object
              mts <- matrix(NA, ncol = length(series_names), nrow = length(timestamps))
              #mts <- gsub(",", ".", mts)

              colnames(mts) <- series_names
              rownames(mts) <- as.character(timestamps)
              r_names <-  rownames(mts)
              c_names <-  colnames(mts)

              # time series frequency, from the distance between the dates (1 month = monthly, 3 = quarterly)
              freq <- 12 / period_step


              # Loop to create a ts object for each column
              for (i in 1:ncol(mts)) {
                mts[, i] <- ts(data[, i], start = timestamps[1], frequency = freq)
              }

              #browser()
              mts <- gsub(",", ".", mts)
              numeric_matrix <- matrix(unlist(lapply(mts, as.numeric)), nrow = nrow(mts), ncol = ncol(mts))
              rownames(numeric_matrix) <- r_names
              colnames(numeric_matrix) <- c_names

              #return(mts)
              return(numeric_matrix)
          })

#' Constructor (R-like) of the Data_reader object
#'
#' This function creates a Data_reader object capable of reading data from CSV files in ISTAT format and returning it using the \code{read_data()} function.
#' The ISTAT format is a csv file with dates in format YYYYqMM as rownames and time_series names as colnames
#'
#' @param input_source A string with file name (also with path).
#' @return The Data_reader_csv_istat_format object
#' @examples
#' input_data_file_name <- system.file("extdata","SITIC-TUR/grezziTUR.csv", package = "RJDProcessor")
#' input_data_reader <- Data_reader_csv_istat_format(input_source = input_data_file_name)
#' #input_data_reader@read_data()
#' @export
Data_reader_csv_istat_format <- function(input_source = NA, ...) {

  obj <- new("Data_reader_csv_istat_format", input_source = input_source, read_data = function() read_data(obj))

  return(obj)
}


