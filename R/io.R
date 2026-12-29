# reading and writing csv, xlsx, spss, rds, parquet, mat; logs

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# import/export data file
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' read a csv file or other text file, wrapper of \code{\link{read.csv}}
#' @details Spaces at the start and end of text are removed, as in \code{\link{ez.readx}}.
#' @param path path of the file
#' @param ... passed to \code{\link{read.csv}}, eg, header=FALSE, sep="\\t", stringsAsFactors=TRUE, fileEncoding
#' @param skip.rows lines to leave out, eg, 1:3 for the first three. Negative numbers count from the end: -1 is the last line
#' @param tolower whether to convert all column names to lower case
#' @param makenames TRUE makes the column names valid and unique: other characters become ".", an "X" goes before a number, a second "a" becomes "a.1".
#' With FALSE, also pass check.names=FALSE to keep the names as they are in the file
#' @param blanks.as.na whether text that is one of na.strings becomes NA. With FALSE, only NA does
#' @param na.strings the text that becomes NA, case sensitive. A column of numbers with "." for missing values becomes numeric
#' @return a data frame
#' @examples
#' file = tempfile(fileext=".csv")
#' ez.savet(iris, file)
#' d = ez.readt(file)
#' d = ez.readt(file, skip.rows=c(2,-1))    # without the first and the last row of data
#' @seealso \code{\link{ez.savet}}, \code{\link{ez.readx}} for Excel
#' @export
ez.readt = function(path, ..., skip.rows=NULL, tolower=FALSE, makenames=TRUE, blanks.as.na=TRUE, na.strings=c('','.','NA')){
    path=ez.fullpath(path)
    if (!blanks.as.na) na.strings = 'NA'    # the default of read.csv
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
        result = read.csv(text=tmp, na.strings=na.strings, ...)
    } else {
        result = read.csv(path, na.strings=na.strings, ...)
    }
    # text with spaces around it is one of na.strings only after trimming
    result = .clean.data(result,FALSE,na.strings,tolower,makenames)
    return(result)
}

#' save data as a csv file or other text file, without row names, wrapper of \code{\link{write.csv}}
#' @param data a data frame, matrix, list or vector
#' @param path path of the file. If it does not end with .csv, or with col.names=FALSE, \code{\link{write.table}} writes it:
#' values are then separated by spaces, unless sep is given
#' @param row.names save the row names
#' @param col.names save the column names
#' @param na the text for NA, empty by default
#' @param ... passed to \code{\link{write.csv}} or \code{\link{write.table}}, eg, sep="\\t", quote=FALSE, fileEncoding
#' @return the full path, invisibly
#' @examples
#' \dontrun{
#' ez.savet(iris, "iris.csv")
#' ez.savet(iris, "iris.txt", sep="\t", quote=FALSE)
#' }
#' @seealso \code{\link{ez.readt}}, \code{\link{ez.savex}} for Excel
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

#' save one R object to an rds file, same as \code{\link{saveRDS}}
#' @param data any R object
#' @param path path of the file
#' @param ... passed to \code{\link{saveRDS}}
#' @note To save several objects with their names, use base R: \code{save(x, y, file='my.rda')}, or \code{save.image(file='my.rda')} for all.
#' \code{load('my.rda')} brings them back under the same names
#' @examples
#' \dontrun{
#' ez.saver(iris, "iris.rds")
#' d = ez.readr("iris.rds")
#' }
#' @seealso \code{\link{ez.readr}}
#' @export
ez.saver = function(data, path, ...) saveRDS(data, path, ...)

#' @rdname ez.saver
#' @export
ez.writer = ez.saver

#' read the R object in an rds file, same as \code{\link{readRDS}}
#' @param path path of the file
#' @param ... passed to \code{\link{readRDS}}
#' @return the object. Assign it: obj = ez.readr(path)
#' @seealso \code{\link{ez.saver}}
#' @export
ez.readr = function(path, ...) readRDS(path, ...)

#' read a parquet file (a compact, fast format for large tables), same as \code{\link[arrow]{read_parquet}}
#' @param path path of the file
#' @param ... passed to \code{\link[arrow]{read_parquet}}
#' @seealso \code{\link{ez.readplist}} for several files, \code{\link{ez.savep}}
#' @export
ez.readp = function(path, ...) arrow::read_parquet(path, ...)

#' read several parquet files with the same columns into one data frame
#' @param paths a vector or list of paths
#' @param ... passed to \code{\link[arrow]{read_parquet}}
#' @return a data frame with the rows of all files, joined by \code{\link[data.table]{rbindlist}}
#' @examples
#' \dontrun{
#' d = ez.readplist(ez.ls("*.parquet"))
#' }
#' @seealso \code{\link{ez.readp}}
#' @export
ez.readplist = function(paths,...){
    data = lapply(paths,arrow::read_parquet,...)
    data = data.frame(data.table::rbindlist(data))
    return(data)
}

#' save a data frame to a parquet file (a compact, fast format for large tables), same as \code{\link[arrow]{write_parquet}}
#' @param data a data frame
#' @param path path of the file
#' @param ... passed to \code{\link[arrow]{write_parquet}}
#' @seealso \code{\link{ez.readp}}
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
#     # .blank2na trick, trimws both value and value labels without converting to NA
#     if (!blanksAsNA) result[]=lapply(result,.blank2na,na.strings=NULL)
#     if (blanksAsNA) result[]=lapply(result,.blank2na,na.strings=na.strings)
#     # xlsx::read.xlsx internally deals with col names. I still keep makenames for consistency with ez.readx
#     if (length( ez.duplicated(names(result),value=T) )>0) {ez.pprint(sprintf('Duplicated col names found: %s. Will be handeled if makenames=T', toString(ez.duplicated(names(result),value=T)) ),color='red')}
#     colnames(result) <- make.names(colnames(result),unique=TRUE,allow_=TRUE)
#     return(result)
# }

#' read a sheet of an Excel file (xlsx), wrapper of \code{\link[openxlsx]{read.xlsx}}
#' @details Spaces at the start and end of text are removed.
#' @param path path of the file
#' @param sheet name or number of the sheet
#' @param tolower whether to convert all column names to lower case
#' @param stringsAsFactors whether text becomes a factor. This includes numbers that are stored as text in Excel
#' @param blanks.as.na whether text that is one of na.strings becomes NA
#' @param na.strings the text that becomes NA, case sensitive, eg, c('','.','NA','na','N/A','n/a','NaN','nan')
#' @param makenames TRUE makes the column names valid and unique: other characters become ".", an "X" goes before a number, a second "a" becomes "a.1".
#' FALSE keeps them as they are
#' @param detectDates whether to recognize dates. Otherwise they are numbers, see \code{\link{ez.date}}
#' @param ... passed to \code{\link[openxlsx]{read.xlsx}}, eg, startRow, colNames=FALSE, rows, cols
#' @return a data frame
#' @examples
#' file = tempfile(fileext=".xlsx")
#' ez.savex(iris, file)
#' d = ez.readx(file)
#' d = ez.readx(file, sheet="Sheet1", cols=1:2)
#' @seealso \code{\link{ez.readxlist}} for all sheets, \code{\link{ez.savex}}
#' @export
ez.readx = function(path, sheet=1, tolower=FALSE, stringsAsFactors=FALSE, blanks.as.na=TRUE, na.strings=c('','.'), makenames=TRUE, detectDates=TRUE, ...){
    path=ez.fullpath(path)
    result = openxlsx::read.xlsx(path, sheet, detectDates=detectDates, ...)
    if (is.null(result)) return(data.frame())    # an empty sheet, openxlsx gives a warning
    result = .clean.data(result,stringsAsFactors,if (blanks.as.na) na.strings,tolower,makenames)
    return(result)
}

#' read all sheets of an Excel file (xlsx)
#' @param print2scr print the numbers and names of the sheets
#' @param ... passed to \code{\link{ez.readx}}
#' @inheritParams ez.readx
#' @return a list with a data frame for each sheet. The names of the list are the names of the sheets
#' @examples
#' file = tempfile(fileext=".xlsx")
#' ez.savexlist(list(flowers=iris, cars=mtcars), file)
#' d = ez.readxlist(file)
#' names(d)
#' @seealso \code{\link{ez.readx}} for one sheet, \code{\link{ez.savexlist}}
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
# what ez.readt, ez.readx, ez.reads and ez.reads2 do with the data: text to factors, spaces trimmed and na.strings to NA (NULL=none), column names
.clean.data = function(df, stringsAsFactors, na.strings, tolower, makenames) {
    # atm2fac of the SPSS functions is only for numbers with labels (gender 1/2), this is for text (group control/patient)
    # http://stackoverflow.com/a/20638742/2292993
    if (stringsAsFactors) df[] = lapply(df, .char2factor)
    # SPSS pads text at the end, and haven only trims the end. trimws() alone would lose the attributes and not trim the value labels:
    # .blank2na trims both values and value labels, with na.strings=NULL without converting to NA
    df[] = lapply(df, .blank2na, na.strings=na.strings)
    .clean.colnames(df, tolower, makenames)
}

.clean.colnames = function(df, tolower, makenames) {
    if (tolower) names(df) = tolower(names(df))
    dups = ez.duplicated(names(df),value=TRUE)
    if (length(dups)>0) ez.pprint(sprintf('Duplicated col names found: %s. Will be handeled if makenames=T', toString(dups)),color='red')
    if (makenames) names(df) = make.names(names(df),unique=TRUE,allow_=TRUE)
    return(df)
}

# a column with value labels to factor, with its labels
.labelled2factor = function(x) {
    labs = attr(x, 'labels', exact=TRUE); lab = attr(x, 'label', exact=TRUE)
    if (!is.atomic(x) || is.null(labs)) return(x)
    x = as.factor(x)
    attr(x, 'labels') = labs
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

#' read an SPSS file (sav), with its variable labels and value labels
#' @details Wrapper of \code{\link[haven]{read_sav}}. Spaces at the start and end of text are removed, SPSS itself adds some at the end.
#' \cr \code{\link{ez.reads2}} does the same with the foreign package. The differences:
#' \tabular{lll}{
#'   \tab ez.reads (haven) \tab ez.reads2 (foreign) \cr
#'   text of more than 255 characters \tab fine \tab split into several columns \cr
#'   Date, Time \tab become Date, hms/difftime \tab become numbers, see \code{\link{ez.date}}, \code{\link{ez.time}} \cr
#' }
#' @param path path of the file
#' @param atm2fac what to do with a variable that has value labels, eg, gender 1/2 with the labels Male/Female:
#' \cr 1: numbers 1/2, the labels are kept as an attribute
#' \cr 2: factor 1/2, the labels are kept as an attribute. Best most of the time
#' \cr 3: factor Male/Female, without the attribute. Useful for plots
#' @param usrna TRUE turns the values that are defined as missing in SPSS into NA, FALSE keeps their codes
#' @param tolower whether to convert all column names to lower case
#' @param stringsAsFactors whether text becomes a factor
#' @param blanks.as.na whether text that is one of na.strings becomes NA
#' @param na.strings the text that becomes NA, case sensitive, eg, c('','.','NA','na','N/A','n/a','NaN','nan')
#' @param makenames TRUE makes the column names valid and unique: other characters (eg, @@) become ".", an "X" goes before a number, a second "a" becomes "a.1".
#' FALSE keeps them as they are
#' @param ... passed to \code{\link[haven]{read_sav}}
#' @return a data frame. See \code{\link{ez.label.var}} and \code{\link{ez.label.val}} for the labels
#' @examples
#' \dontrun{
#' d = ez.reads("data.sav")
#' ez.label.var(d)              # variable labels
#' d = ez.reads("data.sav", atm2fac=3)
#' }
#' @seealso \code{\link{ez.reads2}}, \code{\link{ez.saves}}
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
    if (atm2fac==3) result[]=lapply(result, function(x) {ez.2label(x,print2scr=FALSE)})
    result = .clean.data(result,stringsAsFactors,if (blanks.as.na) na.strings,tolower,makenames)
    # hack begin: atomic with attributes to factor, do this after trimming spaces, esp for factor
    # because factor(trimws(x,'both')) would remove attributes
    # haven packag uses 'labels' attr
    if (atm2fac==2) result[] = lapply(result, .labelled2factor)
    # hack end: atomic with attributes to factor
    return(result)
}

#' read an SPSS file (sav) with the foreign package, for files that \code{\link{ez.reads}} cannot read
#' @details Wrapper of \code{\link[foreign]{read.spss}}. Prefer \code{\link{ez.reads}}, which has a table of the differences.
#' \cr
#' \cr The type in SPSS (numeric, string) matters: a string stays text, also if it has only numbers. The measure (scale, ordinal, nominal) does not matter.
#' \cr Spaces at the start and end of text are removed. Characters such as @@ in column names become "."
#' @param path path of the file
#' @param usrna TRUE turns the values that are defined as missing in SPSS into NA, FALSE keeps their codes. Should generally be TRUE, because most R functions do not know about these codes
#' @param makenames has no effect here, because foreign has changed the names already
#' @param ... passed to \code{\link[foreign]{read.spss}}
#' @inheritParams ez.reads
#' @return a data frame. See \code{\link{ez.label.var}} and \code{\link{ez.label.val}} for the labels
#' @note foreign can add variables that are not in the file, see https://stackoverflow.com/a/7724879/2292993
#' @seealso \code{\link{ez.reads}}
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
                                                 trim_values = TRUE, reencode = NA, use.missings = usrna,
                                                 duplicated.value.labels = 'condense', ...))
    # Important: cannot trim trailing (and leading) string space
    # trim.factor.names, trim_values in \code{\link[foreign]{read.spss}} seems not working???
    # --Where does the trailing spaces come from --String var padded to Width in SPSS
    # convert foreign attr to haven attr format, before the columns are renamed
    result = .haven.labels(result)
    result = .clean.data(result,stringsAsFactors,if (blanks.as.na) na.strings,tolower,makenames)
    # hack begin: atomic with attributes to factor, do this after trimming spaces, esp for factor
    # because factor(trimws(x,'both')) would remove attributes
    if (atm2fac) result[] = lapply(result, .labelled2factor)
    # hack end: atomic with attributes to factor

    return(result)
}

#' save a data frame as an SPSS file (sav), with its variable labels and value labels
#' @details A factor with numbers as levels is saved as these numbers, any other factor as 1, 2, 3 etc with its levels as value labels.
#' \cr Text can be long, but SPSS 12 or older cannot read more than 255 characters, and \code{\link{ez.reads2}} splits it into several columns.
#' @param data a data frame
#' @param path path of the .sav file
#' @examples
#' \dontrun{
#' ez.saves(iris, "iris.sav")
#' }
#' @seealso \code{\link{ez.reads}}
#' @export
ez.saves = function(data, path){
    .check.save(data, path, "a data frame", is.data.frame(data))
    path=ez.fullpath(path)
    # http://www-01.ibm.com/support/docview.wss?uid=swg21476969
    # For SPSS Version 12 and below, The maximum numeric width is 16 and the maximum string width is 255
    # The maximum string width on SPSS versions V13 and later is now 32767.
    # The maximum numeric width on SPSS versions V13 and later is now 40.
    data = .haven.labels(data)
    data[] = lapply(data, function(x) {
        labs = attr(x,'labels',exact=TRUE); lab = ez.label.var(x)
        if (is.factor(x)) {
            codes = suppressWarnings(as.numeric(levels(x)))
            # labels of text that is numbers, "1"
            if (!anyNA(codes) && is.character(labs) && !anyNA(suppressWarnings(as.numeric(labs)))) labs = stats::setNames(as.numeric(labs), names(labs))
            if (!anyNA(codes) && !is.character(labs)) {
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

#' save data as an Excel file (xlsx) with one sheet
#' @details Wrapper of \code{\link[openxlsx]{writeData}}. An existing file is overwritten. TRUE/FALSE is saved as 1/0.
#' @param data a data frame, matrix, list or vector
#' @param path path of the file
#' @param sheet name of the sheet
#' @param filter whether to add the filter buttons of Excel
#' @param row.names save the row names, as a first column "rowname"
#' @param col.names save the column names
#' @param ... passed to \code{\link[openxlsx]{writeData}}, eg, startCol, startRow, borders, headerStyle
#' @return the full path, invisibly
#' @examples
#' \dontrun{
#' ez.savex(iris, "iris.xlsx")
#' ez.savex(mtcars, "cars.xlsx", row.names=TRUE)
#'
#' # with lines, and a header in white on blue
#' hs = openxlsx::createStyle(textDecoration="BOLD", fontColour="#FFFFFF", fontSize=12,
#'                            fontName="Arial Narrow", fgFill="#4F80BD")
#' ez.savex(iris, "iris.xlsx", borders="rows", headerStyle=hs)
#' }
#' @seealso \code{\link{ez.savexlist}} for several sheets, \code{\link{ez.readx}}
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

#' save several data frames as an Excel file (xlsx), each in its own sheet
#' @details An existing file is overwritten. TRUE/FALSE is saved as 1/0.
#' @param data a list of data frames, eg, list(sheetA=df1,sheetB=df2). Without names, the sheets are Sheet1, Sheet2 etc.
#' Names longer than 31 characters are cut off, because Excel does not allow them
#' @param path path of the file
#' @param filter whether to add the filter buttons of Excel
#' @param row.names save the row names, as a first column "rowname". Unlike in \code{\link{ez.savex}}, TRUE by default
#' @param col.names save the column names
#' @param ... passed to \code{\link[openxlsx]{writeData}}
#' @return the full path, invisibly
#' @examples
#' \dontrun{
#' ez.savexlist(list(flowers=iris, cars=mtcars), "data.xlsx")
#' }
#' @seealso \code{\link{ez.savex}} for one sheet, \code{\link{ez.readxlist}}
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

#' save variables to a mat file for matlab, wrapper of R.matlab::writeMat
#' @details Logicals are saved as 0/1, and vectors as 1 x n, because R.matlab alone does not save them so that matlab can open them properly.
#' A column of a data frame that is a factor may not work well, convert it to text or numbers before.
#' @param vars the names of the variables as one text, separated by commas, eg, 'var1, var2, var3'. They must exist where the function is called
#' @param path path of the file, with or without '.mat'
#' @examples
#' A = matrix(c(2,3,4,2, 1,1,2,6, 8,3,9,7), 3, 4, byrow=TRUE)
#' b = c(3, 5, 1, 9, 18, 2)        # vector, saved as 1x6
#' words = c("from", "R", "to", "Matlab")
#' bool = TRUE
#' file = tempfile(fileext=".mat")
#' ez.savem("A, b, words, bool", file)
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
        # is.vector is FALSE for a vector with labels
        for (name in c('label','labels','value.labels')) attr(v, name) = NULL
        if (is.vector(v) && !is.list(v)) t(v) else v
    })
    do.call(R.matlab::writeMat, c(list(fn), values))
}

#' @rdname ez.savem
#' @export
ez.writem = ez.savem

#' show the content of a text file, read-only, wrapper of \code{\link{file.show}}
#' @param path path of the file
#' @seealso \code{\link{ez.edit}}
#' @export
ez.type = function(path){
    path=ez.fullpath(path)
    result = file.show(path,title='File (read-only)')
}

#' open a text file in the editor of R or RStudio, wrapper of \code{\link{file.edit}}
#' @param path path of the file
#' @seealso \code{\link{ez.type}} to only look at it, \code{\link{sedit}} for Sublime Text, \code{\link{ez.open}} for the default program
#' @export
ez.edit = function(path){
    path=ez.fullpath(path)
    result = file.edit(path)
}

#' write everything that is printed also to a log file, wrapper of \code{\link{sink}}
#' @details Messages, warnings and errors are not written to the file.
#' \cr Only one log can be on: starting another one stops the first.
#' @param path path of the log file
#' @param mode a=append to an existing file, w=overwrite it
#' @param timestamp whether to write the date and time at the start and at the end
#' @return nothing
#' @examples
#' \dontrun{
#' ez.logon("thelog.txt")
#' print("this is on the screen and in the file")
#' ez.logoff()
#' }
#' @seealso \code{\link{ez.print}}, which writes one text to a file
#' @export
ez.logon = function(path='log.txt',mode='a',timestamp=TRUE){
    .log.stop()
    sink(path,append=mode=='a',split=TRUE)
    .log$level = sink.number(); .log$timestamp = timestamp
    if (timestamp) {cat(sprintf('...log on at %s...\n', date()))}
}

#' @rdname ez.logon
#' @export
ez.logoff = function(){
    if (!.log.stop()) ez.pprint('no log is on')
}

# level: the number of the sink of the log that is on
.log = new.env()

# stops the log, if one is on. Returns whether there was one
.log.stop = function() {
    on = !is.null(.log$level) && sink.number()>=.log$level
    if (on) {
        if (.log$timestamp) {cat(sprintf('...log off at %s...\n\n', date()))}
        # with those that were started after it
        while (sink.number()>=.log$level) sink()
    }
    .log$level = NULL
    return(on)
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

#' convert column numbers to the letters of Excel, or letters to numbers
#' @param col numbers or letters, one or several: 1 = A, 26 = Z, 27 = AA, 703 = AAA
#' @return letters for numbers, and numbers for letters
#' @examples
#' ez.xlcolconv(27)      # "AA"
#' ez.xlcolconv("AA")    # 27
#' @export
# Vectorize in case you want to pass more than one column name in a single call
ez.xlcolconv = Vectorize(xlcolconv)

#' open an Excel file in Microsoft Excel and save it again (macOS only)
#' @details For a file that was written by a package and that another program cannot read well. The file is replaced.
#' Excel is closed afterwards if it was not open before.
#' @param path path of the file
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
