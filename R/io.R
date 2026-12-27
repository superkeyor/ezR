# reading and writing csv, xlsx, spss, rds, parquet, mat; logs

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# import/export data file
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' read csv table, wrapper of \code{\link{read.csv}}
#' @description read csv table/text, wrapper of \code{\link{read.csv}}
#' @param path path of the file
#' @param ... more useful parameters from \code{\link{read.table}} \code{\link{read.csv}}, eg. strip.white, blank.lines.skip, na.strings, stringsAsFactors
#' @param skip.rows rows to skip (1 based) before read in, eg 1:3, if negative,eg, -3:-5, counting from the last line
#' @param tolower whether to convert all column names to lower case
#' @param makenames if F, keep as is. if T, call make.names(unique=TRUE,allow_=TRUE) _ kept, The character "X" is prepended if necessary. All invalid characters are translated to "." .1 .2 etc appended for uniqueness
#' @return a data frame
#' @examples
#' read.table(file, header = FALSE, sep = "",
#'            dec = ".", numerals = c("allow.loss", "warn.loss", "no.loss"),
#'            row.names, col.names, as.is = !stringsAsFactors,
#'            na.strings = "NA", colClasses = NA, nrows = -1,
#'            skip = 0, check.names = TRUE, fill = !blank.lines.skip,
#'            strip.white = FALSE, blank.lines.skip = TRUE,
#'            comment.char = "#",
#'            allowEscapes = FALSE, flush = FALSE,
#'            stringsAsFactors = default.stringsAsFactors(),
#'            fileEncoding = "", encoding = "unknown", text, skipNul = FALSE)
#'
#' read.csv(file, header = TRUE, sep = ",",
#'          dec = ".", fill = TRUE, comment.char = "", ...)
#' @export
ez.readt = function(path, ..., skip.rows=NULL, tolower=FALSE, makenames=TRUE){
    path=ez.fullpath(path)
    if (!is.null(skip.rows)) {
        tmp = suppressWarnings(readLines(path))
        skip.rows = sapply(skip.rows,function(skip, len) ifelse(skip>0,skip,len+skip+1), length(tmp))
        tmp = tmp[-(skip.rows)]
        # solution 1:
        # tmpFile = tempfile()
        # on.exit(unlink(tmpFile))
        # writeLines(tmp,tmpFile)
        # file = tmpFile

        # # solution 2:
        # file = textConnection(tmp)

        # solution 3:
        result = read.csv(text=tmp, ...)
    } else {
        result = read.csv(path, ...)
    }
    result = .clean.colnames(result,tolower,makenames)
    return(result)
}

#' wrapper of write.csv, but with row.names removed, alias of \code{\link{ez.write}}, wrapper of \code{\link{write.csv}}
#' @param data a data frame, matrix, list or vector
#' @param path path of the file
#' @param row.names save the row names
#' @param col.names save the column names
#' @param na the text for NA
#' @param ... passed to \code{\link{write.csv}}
#' @return file path
#' @examples
#' # (data, path="RData.csv", row.names=FALSE, col.names=TRUE, append = FALSE, quote = TRUE, sep = ",",
#' #             na = "NA", dec = ".",
#' #             col.names = TRUE, qmethod = c("escape", "double"),
#' #             fileEncoding = "")
#' # dec: decimal point
#' # sep: not applicable when file is csv
#' @export
ez.savet = function(data, path="RData.csv", row.names=FALSE, col.names=TRUE, na = "", ...){
    .check.save(data, path, "a data frame, matrix, list or vector", is.list(data) || is.atomic(data) && !is.null(data))
    path=ez.fullpath(path)
    # hack to remove row.names, http://stackoverflow.com/questions/12117629/
    data = data.frame(data)
    if (row.names==FALSE) {rownames(data) = NULL}
    if (col.names==TRUE & tools::file_ext(path)=='csv') {
        write.csv(x=data, file=path, row.names=row.names, na=na, ...)
    }else{
        # hack to not save col names http://stackoverflow.com/a/19227265/2292993
        # why not write.table for both?
        # because write.table can be slow for data frames with large numbers (hundreds or more) of columns
        write.table(x=data, file=path, row.names=row.names, col.names=col.names, na=na, ...)
    }
    return(invisible(path))
}

#' @rdname ez.savet
#' @export
ez.writet = ez.savet

#' save one (only one) object to a rds file
#' @param data any R object
#' @param path path of the file
#' @param ... passed to \code{\link{saveRDS}}
#' @note alias of \code{\link{saveRDS}}
#' \cr x=5; saveRDS(x, "my.rds")
#' \cr
#' \cr usage for save (you have to always explicitly specify file=):
#' \cr      1) save(x, file='my.rda'), save(x, y, file='my.rda'), save('x', y, file='my.rda')
#' \cr      2) save(list='x', file='my.rda'), save(list=c('x', 'y'), file='my.rda')
#' \cr      the variable name will also be the same as when you save
#' \cr      if you want a different name, you have to assign variable to that name first
#' \cr
#' \cr save.image(file='my.rda')
#' \cr
#' \cr load(file)
#' @export
ez.saver = function(data, path, ...) saveRDS(data, path, ...)

#' @rdname ez.saver
#' @export
ez.writer = ez.saver

#' read a rds file which contains only one obj
#' @param path path of the file
#' @param ... passed to \code{\link{readRDS}}
#' @note alias of \code{\link{readRDS}}
#' \cr obj = ez.readr(path)
#' @export
ez.readr = function(path, ...) readRDS(path, ...)

#' read a parquet (a columnar storage file format) file
#' @param path path of the file
#' @param ... passed to \code{\link[arrow]{read_parquet}}
#' @note alias of \code{\link[arrow]{read_parquet}}
#' @export
ez.readp = function(path, ...) arrow::read_parquet(path, ...)

#' read a list of parquet (a columnar storage file format) file
#' @param paths a vector or list of paths
#' @param ... passed to \code{\link[arrow]{read_parquet}}
#' @note Returns a data.frame. Use \code{\link[data.table]{rbindlist}}. ... passed to \code{\link[arrow]{read_parquet}}
#' @export
ez.readplist = function(paths,...){
    data = lapply(paths,arrow::read_parquet,...)
    data = data.frame(data.table::rbindlist(data))
    return(data)
}

#' save a df to a parquet (a columnar storage file format) file
#' @param data a data frame
#' @param path path of the file
#' @param ... passed to \code{\link[arrow]{write_parquet}}
#' @note alias of \code{\link[arrow]{write_parquet}}
#' @export
ez.savep = function(data, path, ...) arrow::write_parquet(data, path, ...)

#' @rdname ez.savep
#' @export
ez.writep = ez.savep

# #' read an xlsx file, wrapper of \code{\link[xlsx]{read.xlsx}} from the xlsx package, internally trim (leading and trailing) string spaces
# #' @description read an xlsx file, wrapper of \code{\link[xlsx]{read.xlsx}} from the xlsx package, internally trim (leading and trailing) string spaces
# #' @param tolower whether to convert all column names to lower case
# #' @param stringsAsFactors T/F
# #' @param blanksAsNA T/F, converts factor or character vector elements to NA if matching na.strings
# #' @param na.strings only applicable if blanks.as.na=TRUE. e.g., c('','.','NA','na','N/A','n/a','NaN','nan')
# #' @param makenames if F, keep as is. if T, call make.names(unique=TRUE,allow_=TRUE) _ kept, The character "X" is prepended if necessary. All invalid characters are translated to "." .1 .2 etc appended for uniqueness
# #' \cr in fact, makenames is ignored, because xlsx::read.xlsx internally deals with col names. I still keep it for consistency with ez.readx
# #' @param detectDates If TRUE, attempt to recognise dates and perform conversion.
# #' \cr in fact, detectDates is ignored, because xlsx::read.xlsx internally deals with dates. I still keep it for consistency with ez.readx
# #' @return when stringsAsFactors=T, in the returned data frame, string to factor
# #' \cr number stored as text in excel (->string) -> factor
# #' \cr dates and datetimes will be auto converted, duplicate or illegal col names as variables will also be auto dealt with
# #' @examples
# #' read.xlsx(file, sheetIndex, sheetName=NULL, rowIndex=NULL,
# #'           startRow=NULL, endRow=NULL, colIndex=NULL,
# #'           as.data.frame=TRUE, header=TRUE, colClasses=NA,
# #'           keepFormulas=FALSE, encoding="unknown", ...)
# #' colClasses: Only numeric, character, Date, POSIXct, column types are accepted
# #' colClasses=c("Date", "character","integer", rep("numeric", 2),  "POSIXct")
#  @export
# ez.readx2 = function(file, sheetIndex=1, tolower=FALSE, stringsAsFactors=FALSE, blanksAsNA=TRUE, na.strings=c('','.'), makenames=TRUE, detectDates=TRUE, ...){
#     result = xlsx::read.xlsx(file, sheetIndex, ...)
#     if (tolower) names(result) = tolower(names(result))
#     # char to factor
#     if (stringsAsFactors) result[sapply(result, is.character)] <- lapply(result[sapply(result, is.character)], as.factor)
#     # trim spaces
#     # result[]=lapply(result, function(x) if (is.factor(x)) factor(trimws(x,'both')) else x)
#     # result[]=lapply(result, function(x) if(is.character(x)) trimws(x,'both') else(x))
#     # the above codes do not trim value labels
#     # ez.blank2na trick, trimws both value and value labels without converting to NA
#     if (!blanksAsNA) result[]=lapply(result,ez.blank2na,na.strings=NULL)
#     if (blanksAsNA) result[]=lapply(result,ez.blank2na,na.strings=na.strings)
#     # xlsx::read.xlsx internally deals with col names. I still keep makenames for consistency with ez.readx
#     if (length( ez.duplicated(names(result),value=T) )>0) {ez.pprint(sprintf('Duplicated col names found: %s. Will be handeled if makenames=T', toString(ez.duplicated(names(result),value=T)) ),color='red')}
#     colnames(result) <- make.names(colnames(result),unique=TRUE,allow_=TRUE)
#     return(result)
# }

#' read an xlsx file, wrapper of \code{\link[openxlsx]{read.xlsx}}
#' @description uses openxlsx package which does not require java and is much faster, but has a slightly different interface/parameters from xlsx package. internally trim (leading and trailing) string spaces
#' @param path path of the file
#' @param sheet The name or index of the sheet to read data from.
#' @param tolower whether to convert all column names to lower case
#' @param stringsAsFactors T/F
#' @param blanks.as.na T/F, converts factor or character vector elements to NA if matching na.strings
#' @param na.strings only applicable if blanks.as.na=TRUE. e.g., c('','.','NA','na','N/A','n/a','NaN','nan')
#' @param makenames if F, keep as is. if T, call make.names(unique=TRUE,allow_=TRUE) _ kept, The character "X" is prepended if necessary. All invalid characters are translated to "." .1 .2 etc appended for uniqueness
#' @param detectDates If TRUE, attempt to recognise dates and perform conversion.
#' @param ... passed to \code{\link[openxlsx]{read.xlsx}}
#' @return when stringsAsFactors=T, in the returned data frame, string to factor
#' \cr number stored as text in excel (->string) -> factor
#' @examples
#' read.xlsx(xlsxFile, sheet = 1, startRow = 1, colNames = TRUE,
#'          rowNames = FALSE, detectDates = FALSE, skipEmptyRows = TRUE,
#'          rows = NULL, cols = NULL, check.names = FALSE, namedRegion = NULL)
#' @export
ez.readx = function(path, sheet=1, tolower=FALSE, stringsAsFactors=FALSE, blanks.as.na=TRUE, na.strings=c('','.'), makenames=TRUE, detectDates=TRUE, ...){
    path=ez.fullpath(path)
    result = openxlsx::read.xlsx(path, sheet, detectDates=detectDates, ...)
    # char to factor
    if (stringsAsFactors) result[sapply(result, is.character)] = lapply(result[sapply(result, is.character)], as.factor)
    # trim spaces
    # result[]=lapply(result, function(x) if (is.factor(x)) factor(trimws(x,'both')) else x)
    # result[]=lapply(result, function(x) if(is.character(x)) trimws(x,'both') else(x))
    # the above codes do not trim value labels
    # ez.blank2na trick, trimws both value and value labels without converting to NA
    result[]=lapply(result,ez.blank2na,na.strings=if (blanks.as.na) na.strings)
    # openxlsx::read.xlsx supports check.names, but my codes can print out information
    result = .clean.colnames(result,tolower,makenames)
    return(result)
}

#' read all sheets in an xlsx file, optionally prints sheet names, same syntax as \code{\link{ez.readx}}, wrapper of \code{\link[openxlsx]{getSheetNames}} from the openxlsx package
#' @param print2scr print out sheet indices and names, default TRUE
#' @param ... passed to \code{\link{ez.readx}}
#' @inheritParams ez.readx
#' @return a list of sheet as data frame. To get sheetnames, names(result)
#' \cr when stringsAsFactors=T, in the returned data frame, string to factor
#' \cr number stored as text in excel (->string) -> factor
#' @examples
#' readxlist(file, sheet = 1, startRow = 1, colNames = TRUE,
#'          rowNames = FALSE, detectDates = FALSE, skipEmptyRows = TRUE,
#'          rows = NULL, cols = NULL, check.names = FALSE, namedRegion = NULL)
#' @export
ez.readxlist = function(path, print2scr=TRUE, tolower=FALSE, stringsAsFactors=FALSE, blanks.as.na=TRUE, na.strings=c('','.'), makenames=TRUE, ...){
    path=ez.fullpath(path)
    result = list()
    sheetnames = openxlsx::getSheetNames(path)
    for (i in 1:length(sheetnames)) {
        result[[sheetnames[i]]] = ez.readx(path, sheet=i, tolower=tolower, stringsAsFactors=stringsAsFactors, blanks.as.na=blanks.as.na, na.strings=na.strings, makenames=makenames, ...)
        if (print2scr) {cat(i, '\t', sheetnames[i], '\n')}
    }
    return(result)
}

# column names in lower case and made valid and unique, as asked. Tells about duplicates
.clean.colnames = function(df, tolower, makenames) {
    if (tolower) names(df) = tolower(names(df))
    dups = ez.duplicated(names(df),value=TRUE)
    if (length(dups)>0) ez.pprint(sprintf('Duplicated col names found: %s. Will be handeled if makenames=T', toString(dups)),color='red')
    if (makenames) names(df) = make.names(names(df),unique=TRUE,allow_=TRUE)
    return(df)
}

# a column with value labels (in the attribute what) to factor, with its labels
.labelled2factor = function(x, what) {
    labs = attr(x, what, exact=TRUE); lab = attr(x, 'label', exact=TRUE)
    if (!is.atomic(x) || is.null(labs)) return(x)
    x = as.factor(x)
    attr(x, what) = labs
    attr(x, 'label') = lab
    x
}

# text to factor, with its labels
.char2factor = function(x) {
    if (!is.character(x)) return(x)
    result = as.factor(x)
    attributes(result) = c(attributes(result), attributes(x))
    result
}

#' read spss
#' @description ez.reads:  haven (label,labels), usrna always to NA, col width >255 characters OK, Date, Time -> Date, hms/difftime
#' \cr
#' \cr ez.reads2: foreign (variable.labels, value.labels), perserve initial usrna if necessary, col width >255 characters Bad, Date, Time -> numeric.
#' \cr
#' \cr I hacked to trim (leading and trailing) string spaces (The leading spaces could be previously added by user, the trailing could come from SPSS padding to Width). Also, I hacked to auto replace col names (eg, @->.), see param makenames if one wants keep variable names as is.
#' @param path File path to the data file
#' @param atm2fac c(1,2,3). atomic means logic,numeric/double,integer,character/string etc. Char to factor controlled separately by stringsAsFactors.
#' \cr 1: atomic with a value labels attribute kept as is (eg, gender 1/2 numeric). SPSS value label kept as R attribute (Male/Female).
#' \cr 2: atomic with a value labels attribute converted to factor (eg, gender 1/2 factor). SPSS value label kept as R attribute (Male/Female). Should be desirable most of time.
#' \cr 3: atomic with a value labels attribute converted to factor, also factor values replaced by value labels (eg, gender Male/Female factor). No R attribute. Useful for plotting.
#' @param usrna if TRUE, honor/convert user-defined missing values in SPSS to NA after reading into R; if FALSE, keep user-defined missing values in SPSS as their original codes after reading into R.
#' @param tolower whether to convert all column names to lower case
#' @param stringsAsFactors T/F
#' @param blanks.as.na T/F, converts factor or character vector elements to NA if matching na.strings
#' @param na.strings only applicable if blanks.as.na=TRUE. e.g., c('','.','NA','na','N/A','n/a','NaN','nan')
#' @param makenames if F, keep as is. if T, call make.names(unique=TRUE,allow_=TRUE) _ kept, The character "X" is prepended if necessary. All invalid characters are translated to "." .1 .2 etc appended for uniqueness
#' @param ... passed to \code{\link[haven]{read_sav}}
#' @note wrapper of \code{\link[haven]{read_sav}}, which also takes the ... arguments
#' @export
ez.reads = function(path, atm2fac=2, usrna=TRUE, tolower=FALSE, stringsAsFactors=FALSE, blanks.as.na=TRUE, na.strings=c('','.'), makenames=TRUE, ...){
    path=ez.fullpath(path)
    # internal notes
    # foreign: variable.labels (as df attributes), value.labels
    # haven: label = variable label, labels = value labels
    # I try to convert foreign attr to haven attr format

    # plain columns: drops the class and the file details of haven (display format, width etc),
    # which would cause: attributes are not identical across measure variables
    plain = function(x) {
        if (inherits(x,'haven_labelled')) x = unclass(x)
        for (a in setdiff(names(attributes(x)), c('class','levels','tzone','units','label','labels'))) attr(x,a) = NULL
        x
    }
    result = haven::read_sav(path, user_na=!usrna, ...)
    result = data.frame(lapply(result, plain), check.names=FALSE)
    if (atm2fac==3) result[]=lapply(result, function(x) {ez.2label(x)})
    result = .clean.colnames(result,tolower,makenames)

    # the atm2fac/atomic.to.fac only works for variable with numbers with labels/attributes (gender 1/2)
    # not string values (group control/patient)
    # here is a hack from http://stackoverflow.com/a/20638742/2292993
    if (stringsAsFactors) result[] = lapply(result, .char2factor)
    # another hack to trim both leading and trailing spaces (haven only trims trailing)
    # result[]=lapply(result, function(x) if (is.factor(x)) {lab <- attr(x, 'label', exact = T); labs <- attr(x, 'labels', exact = T); x=factor(trimws(x,'both')); attr(x, 'labels') <- labs; attr(x, 'label') <- lab; x} else x)
    # result[]=lapply(result, function(x) if(is.character(x)) {lab <- attr(x, 'label', exact = T); labs <- attr(x, 'labels', exact = T); x=trimws(x,'both'); attr(x, 'labels') <- labs; attr(x, 'label') <- lab; x} else(x))
    # the above codes do not trim value labels
    # ez.blank2na trick, trimws both value and value labels without converting to NA
    result[]=lapply(result,ez.blank2na,na.strings=if (blanks.as.na) na.strings)
    # hack begin: atomic with attributes to factor, do this after trimming spaces, esp for factor
    # because factor(trimws(x,'both')) would remove attributes
    # haven packag uses 'labels' attr
    if (atm2fac==2) result[] = lapply(result, .labelled2factor, 'labels')
    # hack end: atomic with attributes to factor
    return(result)
}

#' read spss
#' @description ez.reads:  haven, usrna always to NA, col width >255 characters OK, Date, Time -> Date, hms/difftime
#' \cr
#' \cr ez.reads2: foreign, perserve initial usrna if necessary, col width >255 characters Bad, Date, Time -> numeric.
#' \cr
#' \cr internally trim (leading and trailing) string spaces (The leading could be previously added by user, the trailing could come from SPSS padding to Width).
#' \cr SPSS numeric -> R numeric
#' \cr SPSS string (could be string of num) -> R character...then, when stringsAsFactors=T... -> R factor.
#' \cr SPSS Type (numeric, string) matters, but Measure (scale, ordinal, nominal) seems to not matter
#' \cr See param for more other details.
#' \cr Also somehow auto replace irregular chars in the col names (eg, @-->.)
#' @param path path of the file
#' @param usrna if TRUE, honor/convert user-defined missing values in SPSS to NA after reading into R; if FALSE, keep user-defined missing values in SPSS as their original codes after reading into R. Should generally be TRUE, because most R stuff does not auto recognize attr well.
#' @param makenames not effective for this function, kept for compatiablity with other functions
#' @param ... passed to \code{\link[foreign]{read.spss}}
#' @inheritParams ez.reads
#' @note As of Nov, 2017, haven package eariler version is somewhat buggy, less powerful, but has been evolving a lot. I am not going to update haven right now. So stick with foreign. Potentially, one can also use SPSS R plugin to pass data between SPSS and R. see the "extra-variable" bug https://stackoverflow.com/a/7724879/2292993
#' @export
ez.reads2 = function(path, atm2fac=2, usrna=TRUE, tolower=FALSE, stringsAsFactors=FALSE, blanks.as.na=TRUE, na.strings=c('','.'), makenames=TRUE, ...){
    path=ez.fullpath(path)
    # internal notes
    # foreign: variable.labels (as df attributes), value.labels
    # haven: label = variable label, labels = value labels
    # I try to convert foreign attr to haven attr format

    if (atm2fac==1) {
        atm2fac=FALSE
        lbl2val=FALSE
    } else if (atm2fac==2) {
        atm2fac=TRUE
        lbl2val=FALSE
    } else if (atm2fac==3) {
        atm2fac=TRUE  # T/F does not matter, essentially 'overwritten' by lbl2val
        lbl2val=TRUE
    }

    # can safely ignore the warnings about type 7 and etc; data is not lost
    # # http://stackoverflow.com/questions/3136293/read-spss-file-into-r

    # for variable label, it is possible to hack to make varialbe label->column name
    # because the function stores read-in info in attributes, see
    # http://www.r-bloggers.com/migrating-from-spss-to-r-rstats/
    # http://stackoverflow.com/questions/19914962/
    # but I do not wanna bother, because sometimes the variable label could have unusal strings (eg punctuation)

    result = suppressWarnings(foreign::read.spss(path, use.value.labels = lbl2val, to.data.frame = TRUE,
                                                 max.value.labels = Inf, trim.factor.names = TRUE,
                                                 trim_values = TRUE, reencode = NA, use.missings = usrna, ...))
    if (stringsAsFactors) result[] = lapply(result, .char2factor)
    result = .clean.colnames(result,tolower,makenames)
    # Important: cannot trim trailing (and leading) string space
    # trim.factor.names, trim_values in \code{\link[foreign]{read.spss}} seems not working???
    # --Where does the trailing spaces come from --String var padded to Width in SPSS
    # hack to remove leading and trailing string spaces
    # result[]=lapply(result, function(x) if (is.factor(x)) {labs <- attr(x, 'value.labels', exact = T); x=factor(trimws(x,'both')); attr(x, 'value.labels') <- labs; x} else x)
    # result[]=lapply(result, function(x) if(is.character(x)) {labs <- attr(x, 'value.labels', exact = T); x=trimws(x,'both'); attr(x, 'value.labels') <- labs; x} else(x))
    # the above codes do not trim value labels
    # ez.blank2na trick, trimws both value and value labels without converting to NA
    result[]=lapply(result,ez.blank2na,na.strings=if (blanks.as.na) na.strings)
    # hack begin: atomic with attributes to factor, do this after trimming spaces, esp for factor
    # because factor(trimws(x,'both')) would remove attributes
    # foreign packag uses 'value.labels' attr
    if (atm2fac) result[] = lapply(result, .labelled2factor, 'value.labels')
    # hack end: atomic with attributes to factor

    # convert foreign attr to haven attr format
    result = ez.labels.swap(result, mode=2)
    result = ez.label.swap(result, mode=2)

    return(result)
}

#' write spss, same as \code{\link{ez.writes}}
#' @description keeps the values, variable labels and value labels.
#' \cr A factor with numbers as levels is saved as these numbers, any other factor as 1, 2, 3 etc with its levels as value labels.
#' @param data a data frame
#' @param path path of the .sav file
#' @export
ez.saves = function(data, path){
    .check.save(data, path, "a data frame", is.data.frame(data))
    path=ez.fullpath(path)
    # http://www-01.ibm.com/support/docview.wss?uid=swg21476969
    # the spss format using an older version format (likely from pspp)
    # For SPSS Version 12 and below, The maximum numeric width is 16 and the maximum string width is 255
    # The maximum string width on SPSS versions V13 and later is now 32767.
    # The maximum numeric width on SPSS versions V13 and later is now 40.

    tmp = apply(data,2,nchar)
    # max(c(NA,NA),na.rm=T) --> -Inf gives out warning
    tmp = suppressWarnings(apply(tmp,2,max,na.rm=TRUE))
    cols = names(data)[which(tmp>255)]
    for (col in cols) {
        ez.pprint(sprintf('%s: some values in this col truncated to 255 characters',col))
        # works fine if less than 255
        data[[col]] = substr(data[[col]],1,255)
    }
    data[] = lapply(data, function(x) {
        labs = attr(x,'labels',exact=TRUE); lab = ez.label.get(x)
        if (is.factor(x)) {
            codes = suppressWarnings(as.numeric(levels(x)))
            if (!anyNA(codes)) {
                x = codes[x]
                if (is.null(labs)) labs = stats::setNames(codes, codes)
            } else if (is.character(labs)) {
                x = as.character(x)
            }
        }
        # haven saves the labels of its own class only. Factors and haven's own columns are fine as they are
        if (!length(labs) || is.factor(x) || inherits(x,'haven_labelled')) return(x)
        attr(x,'labels') = NULL
        haven::labelled(x, labs, lab)
    })
    haven::write_sav(data, path)
}

#' @rdname ez.saves
#' @export
ez.writes = ez.saves

# #' save an xlsx file, alias of \code{\link{ez.writex2}}, wrapper of \code{\link[xlsx]{write.xlsx}} from the xlsx package
# #' @description save an xlsx file, alias of \code{\link{ez.writex2}}, wrapper of \code{\link[xlsx]{write.xlsx}} from the xlsx package
# #' @return returns file path
# #' @examples
# #' (x, file, sheetName="Sheet1", row.names=FALSE,
# #'   col.names=TRUE, append=FALSE, showNA=TRUE)
#  @export
# ez.savex2 = function(x, file="RData.xlsx", sheetName="Sheet1", row.names=FALSE, showNA=FALSE, ...){
#     # hack to remove row.names, http://stackoverflow.com/questions/12117629/
#     # require('xlsx')
#     x = data.frame(x)
#     if (row.names==FALSE) {rownames(x) <- NULL}
#     xlsx::write.xlsx(x=x, file=file, sheetName=sheetName, ..., row.names=row.names, showNA=showNA)
#     # detach("package:xlsx", unload=TRUE)
#     return(invisible(file))
# }

# #' @rdname ez.savex2
#  @export
# ez.writex2 = ez.savex2

#' save an xlsx file, alias of \code{\link{ez.writex}}, wrapper of \code{\link[openxlsx]{writeData}} from the openxlsx package
#' @description uses openxlsx package which does not require java and is much faster, but has a slightly different interface/parameters from xlsx package.
#' \cr Other parameters in \code{\link[openxlsx]{writeData}}. Overwrite existing file.
#' @param data a data frame, matrix, list or vector
#' @param path path of the file
#' @param sheet Name of the worksheet
#' @param filter T/F auto add excel filter
#' @param row.names If TRUE, row names of x are written.
#' @param col.names If TRUE, column names of x are written.
#' @param ... passed to \code{\link[openxlsx]{writeData}}, eg, startCol, startRow, borders, headerStyle
#' @return file path
#' @examples
#' # (data, path, sheet="Sheet1", row.names=FALSE,
#' #   col.names=TRUE)
#'
#' ## write to working directory
#' options("openxlsx.borderColour" = "#4F80BD") ## set default border colour
#' write.xlsx(iris, file = "writeXLSX1.xlsx", colNames = TRUE, borders = "columns")
#' write.xlsx(iris, file = "writeXLSX2.xlsx", colNames = TRUE, borders = "surrounding")
#'
#'
#' hs <- createStyle(textDecoration = "BOLD", fontColour = "#FFFFFF", fontSize=12,
#'                   fontName="Arial Narrow", fgFill = "#4F80BD")
#'
#' write.xlsx(iris, file = "writeXLSX3.xlsx", colNames = TRUE, borders = "rows", headerStyle = hs)
#'
#' ## Lists elements are written to individual worksheets, using list names as sheet names if available
#' l <- list("IRIS" = iris, "MTCATS" = mtcars, matrix(runif(1000), ncol = 5))
#' write.xlsx(l, "writeList1.xlsx")
#'
#' ## different sheets can be given different parameters
#' write.xlsx(l, "writeList2.xlsx", startCol = c(1,2,3), startRow = 2,
#'            asTable = c(TRUE, TRUE, FALSE), withFilter = c(TRUE, FALSE, FALSE))
#' @export
ez.savex = function(data, path="RData.xlsx", sheet="Sheet1", filter=TRUE, row.names=FALSE, col.names=TRUE, ...){
    .check.save(data, path, "a data frame, matrix, list or vector", is.list(data) || is.atomic(data) && !is.null(data))
    path=ez.fullpath(path)
    data = data.frame(data)
    # # openxlsx::write.xlsx does not support (ie, ignore) withFilter, call underlying openxlsx::writeData
    # openxlsx::write.xlsx(x=x, file=file, asTable=FALSE, sheetName=sheetName, ..., rowNames=rowNames, colNames=colNames)
    xlist = stats::setNames(list(data),sheet)
    ez.savexlist(xlist,path=path,filter=filter,row.names=row.names,col.names=col.names,...)
    return(invisible(path))
}

#' @rdname ez.savex
#' @export
ez.writex = ez.savex

#' save multiple data frames to multiple sheets individually
#' @param data a list of data frames. eg, list(sheetA=df1,sheetB=df2) where sheetA/B become sheet names; list(df1,df2) where it auto names Sheet1/2
#' \cr Other parameters in \code{\link[openxlsx]{writeData}}
#' @param path path of the file
#' @param filter auto add excel filter
#' @param row.names save the row names
#' @param col.names save the column names
#' @param ... passed to \code{\link[openxlsx]{writeData}}
#' @return file path
#' @export
ez.savexlist = function(data, path='RData.xlsx', filter=TRUE, row.names = TRUE, col.names = TRUE, ...) {
    # a data frame is a list too, and each column would become a sheet
    .check.save(data, path, "a list of data frames", is.list(data) && !is.data.frame(data))
    path=ez.fullpath(path)

    sheetNames = if (!is.null(names(data))) names(data) else paste0("Sheet",1:length(data))
    wb = openxlsx::createWorkbook(creator = 'openxlsx')

    for (i in 1:length(data)) {
        sheet = data.frame(data[[i]])

        # openxlsx 3.0 seems to have a bug when saving TRUE/FALSE
        # convert to 1/0
        # https://stackoverflow.com/a/30943225/2292993
        cols = sapply(sheet, is.logical)
        if (any(cols)) {
            ez.pprint(sprintf('%s: TRUE/FALSE converted to 1/0',toString(names(which(cols)))))
            sheet[cols] = lapply(sheet[cols], as.numeric)
        }

        # the default rowNames=T has no col name for rowNames, and rowNames saved as string of numbers (not ideal for sorting, ie, '1', '10', '11', '2')
        # hack
        if (row.names) {
            rowname=ez.num(rownames(sheet))
            sheet=dplyr::bind_cols(data.frame('rowname'=rowname),sheet)
        }

        # sheetName too long! Max length is 31 characters., truncate if so
        sheetName = toString(sheetNames[i],width=31)
        openxlsx::addWorksheet(wb, sheetName = sheetName)
        openxlsx::writeData(wb, sheetName, sheet,
          colNames = col.names, rowNames = FALSE,
          withFilter = filter, ...)
    }
    openxlsx::saveWorkbook(wb, file = path, overwrite = TRUE)

    return(invisible(path))
}

#' @rdname ez.savexlist
#' @export
ez.writexlist = ez.savexlist

#' writes .mat files for exporting data to be used with Matlab, more similar to matlab save() syntax
#' @description Writes .mat files for exporting data to be used with Matlab, more similar to matlab save() syntax
#' \cr
#' \cr seems column in a data frame should be atomic if factor does not work well.
#' \cr Writes .mat files to store R session data using the R.matlab package and
#' \cr takes care that logicals and atomic vectors are saved properly: currently,
#' \cr R.matlab does not write logicals and atomic vectors (not 1D arrays/ matrices)
#' \cr in a way that they can be opened properly in Matlab (logicals will not be
#' \cr stored and atomic vectors will be transposed in the Matlab session - but they
#' \cr appear untransposed when read back from the .mat file into R using
#' \cr R.matlab::readMat()). This function is a convenient wrapper for
#' \cr R.matlab::writeMat() that stores logicals as 0 / 1 and that transposes atomic
#' \cr vectors when saving the matfile.
#' @param vars character vector containing a comma separated listing of
#'   variables to be saved in the matfile. The variables have to exist in the
#'   environment where the function was called from. eg. 'var1,var2,   var3' with or without (extra) space
#' @param path file name, a character string, with or without '.mat'
#' @examples
#' A       <- matrix(c(2,3,4,2, 1,1,2,6, 8,3,9,7), 3, 4, byrow = TRUE)
#' b       <- c(3, 5, 1, 9, 18, 2) # atomic vector 1x6
#' cc      <- array(b, c(1, length(b))) # array vector 1x6
#' dd      <- t(cc) # array vector 6x1
#' myChar  <- c("from", "R", "to", "Matlab")
#' bool    <- TRUE # logical
#' k       <- FALSE
#' l       <- FALSE
#' file      <- "mytestmat"
#' vars    <- "A, b, cc, dd, myChar, bool, k, l"
#' ez.savem(vars, file)
#' unlink(paste(file, ".mat", sep = ""))
#' @author Christoph Schmidt <christoph.schmidt@@med.uni-jena.de>
#' @export
# 17.12.15
ez.savem = function(vars, path){
    .check.save(vars, path, "the names of variables, as one text", is.character(vars) && length(vars)==1)
    path=ez.fullpath(path)
    fn=path
    if(!grepl("\\.mat$", fn)){
        fn = paste(fn, ".mat", sep = "")
    }

    varsList = trimws(strsplit(vars, ",", fixed = TRUE)[[1]])
    env = parent.frame()
    absent = varsList[!vapply(varsList, exists, logical(1), envir = env)]
    if (length(absent) > 0) stop("Not found in the calling environment: ", toString(absent))

    # atomic vectors are saved as 1 x n, logicals as 1/0
    values = lapply(mget(varsList, envir = env, inherits = TRUE), function(v) {
        if (is.logical(v)) v[] = as.numeric(v)
        if (is.vector(v) && !is.list(v)) t(v) else v
    })
    do.call(R.matlab::writeMat, c(list(fn), values))
}

#' @rdname ez.savem
#' @export
ez.writem = ez.savem

#' show the content of a file in read-only mode, wrapper of wrapper of \code{\link{file.show}}
#' @param path path of the file
#' @export
ez.type = function(path){
    path=ez.fullpath(path)
    result = file.show(path,title='File (read-only)')
}

#' edit a file, wrapper of wrapper of \code{\link{file.edit}}
#' @param path path of the file
#' @export
ez.edit = function(path){
    path=ez.fullpath(path)
    result = file.edit(path)
}

#' prints/Directs output to both terminal and a file (log.txt) globally, wrapper of \code{\link{sink}}
#' @description recommend to use logon(), logoff(), which are convenient shortcuts of log()
#' @param path name of the log file
#' @param mode a=append; w=overwrite
#' @param status T=open the redirection/file, F=close the redirection
#' @param timestamp T=insert timestamp at the beginning and end, F=otherwise
#' @return nothing
#' @examples
#' # logging on: log("thelog.txt")
#' # logging off: log(status=False)  # no need to pass in the file parameter
#' @seealso \code{\link{ez.print}}
#' @export
ez.log = function(path='log.txt',mode='a',status=TRUE,timestamp=TRUE){
    append = ifelse(mode=='a',TRUE,FALSE)
    if (status) {
        sink(path,append=append,split=TRUE)
        if (timestamp) {cat(sprintf('...log on at %s...\n', date()))}
    }
    else {
        if (timestamp) {cat(sprintf('...log off at %s...\n\n', date()))}
        sink()
    }
}

#' prints/Directs output to both terminal and a file (log.txt) globally, wrapper of \code{\link{ez.log}}
#' @inheritParams ez.log
#' @return nothing
#' @examples
#' # logging on: logon()
#' # logging off: logoff()  # does not accept any parameter
#' @seealso \code{\link{ez.print}}
#' @export
ez.logon = function(path='log.txt',mode='a',status=TRUE,timestamp=TRUE){
    ez.log(path=path,mode=mode,status=status,timestamp=timestamp)
}

#' prints/Directs output to both terminal and a file (log.txt) globally, wrapper of \code{\link{ez.log}}
#' @description does not accept any parameter
#' @return nothing
#' @examples
#' # logging on: logon()
#' # logging off: logoff()  # does not accept any parameter
#' @seealso \code{\link{ez.print}}
#' @export
ez.logoff = function(){
    ez.log(status=FALSE)
}

xlcolconv = function(col){
    # test: 1 = A, 26 = Z, 27 = AA, 703 = AAA
    if (is.character(col)) {
        # codes from https://stackoverflow.com/a/34537691/2292993
        s = col
        # Uppercase
        s_upper = toupper(s)
        # Convert string to a vector of single letters
        s_split = unlist(strsplit(s_upper, split=""))
        # Convert each letter to the corresponding number
        s_number = sapply(s_split, function(x) {which(LETTERS == x)})
        # Derive the numeric value associated with each letter
        numbers = 26^((length(s_number)-1):0)
        # Calculate the column number
        column_number = sum(s_number * numbers)
        return(column_number)
    } else {
        n = col
        letters = ''
        while (n > 0) {
            r = (n - 1) %% 26  # remainder
            letters = paste0(intToUtf8(r + utf8ToInt('A')), letters) # ascii
            n = (n - 1) %/% 26 # quotient
        }
        return(letters)
    }
}

#' excel-style column name converter: number from or to letters
#' @description Excel-style column name converter: number from or to letters. Vectorized.
#' @param col number or letters, input a number (27), output letters ('AA'), vice versa. Vectorized. 1 = A, 26 = Z, 27 = AA, 703 = AAA
#' @export
# Vectorize in case you want to pass more than one column name in a single call
ez.xlcolconv = Vectorize(xlcolconv)

#' open xls file in App and resave
#' @param path file path to xls file
#' @export
ez.resavex = function(path){
    path=ez.fullpath(path)
    # not use, because libre will save as =TRUE() =FALSE()
    # # sometimes, openxlsx are not saved well
    # # let the xlsx file go through libre office to make sure contents are saved OK.
    # LibreOffice = '/Applications/LibreOffice.app/Contents/MacOS/soffice'
    # if (file.exists(LibreOffice)) {
    #     tmpdir = tempdir()
    #     cmd = paste0(LibreOffice, ' --headless --convert-to xlsx ', file, ' --outdir ', tmpdir)
    #     system(cmd, ignore.stdout=T)
    #     file.rename(from=file.path(tmpdir,basename(file)),to=file)
    # }

    # hey, why not just call ms office to open and save
    # https://stackoverflow.com/a/30858839/2292993
    # https://stackoverflow.com/a/24431548/2292993
    # https://apple.stackexchange.com/questions/253705
    cmd = sprintf('
osascript <<\'EOF\'
set file_Name to "%s"

on is_running(appName)
    tell application "System Events" to (name of processes) contains appName
end is_running
set xlsRunning to is_running("Microsoft Excel")

tell application "Microsoft Excel"
    activate
    open (file_Name as POSIX file)
end tell

do shell script "rm -f " & quoted form of file_Name

tell application "Microsoft Excel"
    activate
    save active workbook in file_Name
    close active workbook
end tell

if xlsRunning then

else
    tell application "Microsoft Excel"
        activate
        quit
    end tell
end if

-- tell application "RStudio"
--     activate
-- end tell
EOF
    ', normalizePath(path))
    ez.run(cmd)
    return(invisible(NULL))
}
