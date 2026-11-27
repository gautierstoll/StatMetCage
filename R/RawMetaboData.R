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
              .Object@Device = NA_character_
              .Object@data = data.frame(matrix(0,0,0))
              .Object@header = data.frame(matrix(0,0,0))
            } else {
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
              .Object@header <- .Object@header[-c(1),]
              # Main data
              # Unit line create some error
              DataTable = lapply(Data[tmpFirst+2:length(Data)],function(l){strsplit(l,split = sepCSV)[[1]]})
              DataDF = as.data.frame(do.call("rbind",DataTable))
              colnames(DataDF) = strsplit(Data[tmpFirst],sepCSV)[[1]]
              for (index in (1:length(DataDF[1,]))) {DataDF[,index] = as.character(DataDF[,index])}
              .Object@data = DataDF %>% as_tibble %>%
                mutate(OriginGroup = .Object@header[match(.$`Animal No.`, .Object@header$`Animal No.`),4],
                       OriginDate = .Object@Date,
                       OriginPath = fileName,
                       OriginFile = str_split_1(fileName, "/")[length(str_split_1(fileName, "/"))])
              .Object@header <- .Object@header %>% as_tibble %>%
                mutate_at(3, function(x) as.numeric(gsub(",",".", x))) %>%
                mutate(Date.header = DataDF[1,1], Time.header = DataDF[1,2]) %>%
                mutate(OriginPath = fileName,
                       OriginFile = str_split_1(fileName, "/")[length(str_split_1(fileName, "/"))])
            }
            return(.Object)
          })
