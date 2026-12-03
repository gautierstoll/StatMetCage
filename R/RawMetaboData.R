# RawMetaboData####

## RawMetaboData object ####
# A S4 object in R with initialize

#' Class of raw data parsing
#' It check just if header and data are not empty
#' @slot Date start recording date
#' @slot Batch Batch ID of the recording
#' @slot Device Device model
#' @slot header the rest of information contained in raw data file
#' @slot data the data frame of raw data, one line is a measure, it is sort by animal
#' @export
setClass(Class = "RawMetaboData",
         representation = representation(
           Date = "Date",
           Batch = "character",
           Device = "character",
           header = "data.frame",
           data = "data.frame"
         ),
         validity = function(object){
           if (length(object@header) == 0){
             stop("Empty header")
           }
           if (length(object@data) == 0){
             stop("Empty data")
           }
           return(TRUE)
         }
)


#' Constructor of class RawMetaboData
#' If no fileName submit create an empty RawMetaData object
#' @param fileName .csv file(s) containing raw data
#' @param sepCSV column separator for .csv file, ";" by default
#' @export
#'
setMethod(f="initialize",
          signature = "RawMetaboData",
          definition = function(.Object,fileName,sepCSV = ";"){
            if (missingArg(fileName)){
              .Object@Date = as.Date(x = integer(0), origin = "1970-01-01")
              .Object@Batch = NA_character_
              .Object@Device = NA_character_
              .Object@data = data.frame(matrix(0,0,0))
              .Object@header = data.frame(matrix(0,0,0))
            } else {
              fileName_raw <- gsub("\\..*","",tail(strsplit(fileName, "/")[[1]],1))
              Data <- scan(fileName,what="",sep="\n",dec=",",blank.lines.skip = FALSE)
              Data <- Data[Data != ""]
              tmpFirst <- grep("Date;Time", Data, useBytes = TRUE) # Find the empty row as separation
              # Meta info
              tmp <- strsplit(Data[1:tmpFirst-1], sepCSV)
              .Object@Date = as.Date(tmp[[1]][1], tryFormats = c("%d%m%Y","%Y-%m-%d", "%Y/%m/%d"))
              .Object@Batch = tmp[[1]][2]
              .Object@Device = tmp[[2]][2]
              # Meta data
              .Object@header = as.data.frame(do.call("rbind", sapply(Data[4:tmpFirst-1], strsplit, sepCSV)))
              colnames(.Object@header) <- .Object@header[1,]
              .Object@header <- .Object@header[-1L,]
              .Object@header <- .Object@header %>% as_tibble() %>% mutate(SMC_ID = paste(fileName_raw,`Animal No.`, sep = "_"))
              # Main data
              DataDF = lapply(Data[tmpFirst+2:length(Data)],function(l){strsplit(l,split = sepCSV)[[1]]}) # Unit line create some error
              DataDF = as.data.frame(do.call("rbind",DataDF))
              colnames(DataDF) = strsplit(Data[tmpFirst],sepCSV)[[1]]
              DataDF <- DataDF %>% as_tibble %>%
                mutate_at(vars(-c(1:4)), ~gsub(",","\\.",.)) %>%
                mutate_at(vars(-c(1:4)), ~suppressWarnings(as.numeric(.)))
              DataDF <- right_join(.Object@header %>% select(`Animal No.`, SMC_ID), DataDF, by = "Animal No.")
              .Object@data <- DataDF
            }
            return(.Object)
          })


## RawMetaboData V2 ####
# R6 object version

#' Class of raw data parsing
#' It check just if header and data are not empty
#' @slot Date start recording date
#' @slot Batch Batch ID of the recording
#' @slot Device Device model
#' @slot header the rest of information contained in raw data file
#' @slot data the data frame of raw data, one line is a measure, it is sort by animal
#' @export
setClass(Class = "RawMetaboData",
         representation = representation(
           Date = "Date",
           Batch = "character",
           Device = "character",
           header = "data.frame",
           data = "data.frame"
         ),
         validity = function(object){
           if (length(object@header) == 0){
             stop("Empty header")
           }
           if (length(object@data) == 0){
             stop("Empty data")
           }
           return(TRUE)
         }
)

#' Constructor of class RawMetaboData
#' If no fileName submit create an empty RawMetaData object
#' @param fileName .csv file(s) containing raw data
#' @param sepCSV column separator for .csv file, ";" by default
#' @export
#'
library(R6)

RawMetaboData2 <- R6Class(
  classname = "RawMetaboData2",
  public = list(
    header = NULL,
    df = NULL,
    key = NULL,
    
    initialize = function(header, df, key) {
      # Ensure key exists in both tables
      stopifnot(key %in% names(header), key %in% names(df))
      
      self$header <- as.data.frame(header)
      self$df <- as.data.frame(df)
      self$key <- key
    },
    
    # Filter header using standard R expressions and cascade to df
    filter_header = function(...) {
      # Evaluate the filter condition inside the header environment
      cond <- eval(substitute(...), envir = self$header, enclos = parent.frame())
      cond[is.na(cond)] <- FALSE
      # 1. Subset the header
      self$header <- self$header[cond, , drop = FALSE]
      # 2. Extract surviving keys and filter df
      valid_keys <- self$header[[self$key]]
      self$df <- self$df[self$df[[self$key]] %in% valid_keys, , drop = FALSE]
      
      invisible(self)
    },
    
    export = function(file_path) {
      merged_df <- merge(self$header, self$data, by = self$key)
      write.csv(merged_df, file = file_path, row.names = FALSE)
      invisible(merged_df)
    },
    
    print = function(...) {
      cat("--- HEADER (", nrow(self$header), " rows) ---\n", sep = "")
      print(self$header)
      cat("\n--- DATA FRAME (", nrow(self$df), " rows) ---\n", sep = "")
      print(self$df)
      invisible(self)
    }
  )
)









