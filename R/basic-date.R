# dates, times, age

#' the current date and time as text, eg, for a file name
#' @param format codes for the parts of the date and time, see the examples or \code{\link{strptime}}
#' @return text, by default like 2026-01-31_14-05-59
#' @examples
#' ez.moment()
#' ez.moment('%Y%m%d')
#' # %a  Abbreviated weekday
#' # %A  Full weekday
#' # %b  Abbreviated month
#' # %B  Full month
#' # %c  Locale-specific date and time
#' # %d  Decimal date
#' # %H  Decimal hours (24 hour)
#' # %I  Decimal hours (12 hour)
#' # %j  Decimal day of the year
#' # %m  Decimal month
#' # %M  Decimal minute
#' # %p  Locale-specific AM/PM
#' # %S  Decimal second
#' # %U  Decimal week of the year (starting on Sunday)
#' # %w  Decimal Weekday (0=Sunday)
#' # %W  Decimal week of the year (starting on Monday)
#' # %x  Locale-specific Date
#' # %X  Locale-specific Time
#' # %y  2-digit year
#' # %Y  4-digit year
#' # %z  Offset from GMT
#' # %Z  Time zone (character)
#' @export
ez.moment = function(format='%Y-%m-%d_%H-%M-%S') {
    moment = Sys.time()
    result = format(moment,format)
    return(result)
}

#' convert text, or numbers from Excel, SPSS, Matlab etc, to dates
#' @param x text, a factor with text, or numbers. A factor with numbers as levels is treated as text.
#' A date does not change, and a date with time (POSIXct) loses its time
#' @param origin the program that the numbers come from: 'Excel', 'Matlab', 'R', 'SPSS' or 'Javascript'. Ignored for text.
#' Each program counts from another day: 45000 is 2023-03-15 in Excel, but 2093-03-16 in R
#' @param format how the date is written in the text, see examples. Ignored for numbers
#' @param ... passed to \code{\link{as.Date}}
#' @return a vector of class Date. Text that does not fit the format becomes NA
#' @examples
#' ez.date(44197)                            # "2021-01-01", from Excel
#' ez.date("10/11/2012")                     # "2012-10-11", month first
#' ez.date("11.10.12", format="%d.%m.%y")    # %y for a year with two digits
#' # other formats: "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d", "%Y-%m-%d"
#' @seealso \code{\link{ez.is.date}}, \code{\link{ez.is.date.like}}, \code{\link{ez.age}}, \code{\link{ez.time}}
#' @export
ez.date = function(x,origin="Excel",format="%m/%d/%Y",...) {
    # from R help as.Date()
    origin = toupper(origin)
    if (is.numeric(x)) {
        # https://stackoverflow.com/a/38472078/2292993
        if (origin=='JAVASCRIPT') {
            # javascript is milliseconds
            return( as.Date(as.POSIXct(x/1000, origin="1970-01-01"), tz="UTC") )
        } else if (origin=='EXCEL') {
            # if (origin=='Excel.Mac') origin="1904-01-01"
            # tested on my mac, seems the same as Excel.Win
            return( as.Date(x,origin="1899-12-30",...) )
        } else if (origin=='MATLAB') {
            return( as.Date(x,origin="1970-01-01",...) - 719529 )
        } else if (origin=='R') {
            return( as.Date(x,origin="1970-01-01",...) )
        } else if (origin=='SPSS') {
            # http://scs.math.yorku.ca/index.php/R:_Importing_dates_from_SPSS
            # 24*60*60=86400
            x = x/86400
            return( as.Date(x,origin = "1582-10-14",...) )
        }
        stop('origin must be Excel, Matlab, R, SPSS or Javascript')
    } else if (is.character(x) | is.factor(x)) {
        return(as.Date(x,format=format,...))
    } else {
        # Date, POSIXct, or only NA. as.Date() stops for anything else
        # as.Date() reads POSIXct in UTC, which can be the day before or after. POSIXlt keeps the day as it is shown
        if (inherits(x,'POSIXct')) x = as.POSIXlt(x)
        return(as.Date(x,...))
    }
}

#' convert times of the day from text, Excel or SPSS to a fraction of a day or to a time
#' @param x text, a factor with text, numbers, or a time of class hms or difftime
#' \cr SPSS: 17:48 is the number 64080 (seconds) with the foreign package, or class hms with haven
#' \cr Excel: 17:48:00 or 5:48:00 PM is the number 0.7416667 (fraction of a day)
#' @param origin the program that the numbers come from, 'SPSS' or 'Excel'. Ignored if x is not a number.
#' SPSS stores a time as seconds, Excel as a part of the day: noon is 43200 in SPSS and 0.5 in Excel
#' @param format how the time is written in the text, see examples and \code{\link{strptime}}. Ignored if x is not text
#' @param out.type 'numeric' for a fraction of a day, 'times' or 'time' for a time (24 hours) of class \code{\link[chron]{times}}
#' @param ... passed to \code{\link[chron]{times}}, or for text to \code{\link[chron]{chron}}
#' @return a vector of numbers, or of class times, which as.character(), substr(.,1,5) and as.numeric() can convert
#' @examples
#' ez.time(64080)                                                    # 0.7416667, from SPSS
#' ez.time(0.7416667, origin="Excel", out.type="time")                  # 17:48:00
#' ez.time("15:32", out.type="time")                                 # 15:32:00
#' ez.time("5:20:31 am", format="%I:%M:%S %p", out.type="time")      # 05:20:31. %I is 12 hours, 05 or 5, am or AM are fine
#' @seealso \code{\link{ez.date}}, \code{\link{ez.is.date}}, \code{\link{ez.is.date.like}}, \code{\link{ez.age}}
#' @export
ez.time = function(x,origin='SPSS',format="%H:%M",out.type='numeric',...) {
    if (is.numeric(x)) {
        origin = toupper(origin)
        if (!origin %in% c('SPSS','EXCEL')) stop('origin must be SPSS or Excel')
        if (origin=='SPSS') {
            if (out.type %in% c('time','times')) {
                # https://stackoverflow.com/a/39208186/2292993
                result = chron::times(x/(24*60*60),...)
            }
            if (out.type=='numeric') {
                result = x/(24*60*60)  # SPSS stores as seconds of a day
            }
        }
        if (origin=='EXCEL') {
            # https://stackoverflow.com/a/28044345/2292993
            if (out.type %in% c('time','times')) result = chron::times(x,...)
            if (out.type=='numeric') result = x  # Excel stores as fractions of a day
        }
    }
    if (is.character(x) | is.factor(x)) {
        # https://stackoverflow.com/a/36347366/2292993
        x=format(strptime(x, format = format), "%H:%M:%S")
        result=chron::chron(times.=x,format=c(dates = "m/d/y", times = "h:m:s"),...)
        if (out.type=='numeric') result = as.numeric(result)  # here chron stores as fraction of a day, as.numeric gets you that
    }
    if ( all(class(x) %in% c('hms','difftime')) ) {
        # whatever unit it is stored in. Without the class hms, which ignores units
        result = as.numeric(structure(as.numeric(x), units=attr(x,'units'), class='difftime'), units='days')
        if (out.type %in% c('time','times')) result = chron::times(result,...)
    }
    return(result)
}

#' check if a vector is stored as dates (class Date)
#' @param x a vector
#' @return a single TRUE or FALSE for the whole vector
#' @examples
#' x = c("10/11/2012","10/12/2012")
#' ez.is.date(x)             # FALSE, it is text
#' ez.is.date(ez.date(x))    # TRUE
#' @seealso \code{\link{ez.date}}, \code{\link{ez.is.date.like}}, \code{\link{ez.age}}, \code{\link{ez.time}}
#' @export
ez.is.date = function(x) {
    # https://stackoverflow.com/a/37062951/2292993
    return( inherits(x, 'Date') )
}

#' check which values can be converted to a date
#' @param x a vector of text or numbers
#' @param format how the date is written, see \code{\link{ez.date}}
#' @param ... passed to \code{\link{as.Date}}
#' @return TRUE or FALSE for each element
#' @examples
#' ez.is.date.like(c("10/11/2012","10-12-2012",345), format="%m/%d/%Y")    # TRUE FALSE FALSE
#' @seealso \code{\link{ez.date}}, \code{\link{ez.is.date}}, \code{\link{ez.age}}, \code{\link{ez.time}}
#' @export
ez.is.date.like = function(x,format="%m/%d/%Y",...) {
    # https://stackoverflow.com/a/37062951/2292993
    result = !is.na( as.Date(as.character(x), format = format, ...) )
    return( result )
}

age_calc = function(dob, end.date=Sys.Date(), units='years', precise=TRUE) {
    if (!inherits(dob, "Date") | !inherits(end.date, "Date")) {
        stop("Both dob and end.date must be Date class objects")
    }
    if (any(end.date < dob)) {
        stop("End date must be a date after date of birth")
    }
    if (!units %in% c('years','months','days')) stop("Unrecognized units. Please choose years, months, or days.")
    if (units == 'days') return(difftime(end.date, dob, units = 'days'))

    start = as.POSIXlt(dob)
    end = as.POSIXlt(end.date)
    # whole years or months
    whole = lengths(mapply(seq, as.POSIXct(start), as.POSIXct(end), by = units, SIMPLIFY = FALSE)) - 1
    if (!precise) return(whole)

    # year of POSIXlt counts from 1900
    is_leap = function(d) {y = d$year + 1900; (y %% 4 == 0 & y %% 100 != 0) | y %% 400 == 0}
    if (units == 'months') {
        # month 0-11, -1 is December
        month_length = function(mon) ifelse(mon == 1, ifelse(is_leap(end), 29, 28), ifelse(mon %in% c(3, 5, 8, 10), 30, 31))
        from = start$mday; to = end$mday
        from_length = month_length(end$mon - 1); to_length = month_length(end$mon)
    } else {
        # the same day has the same number in every year
        day = function(d) ifelse(is_leap(d) & d$yday >= 60, d$yday - 1, d$yday)
        year_length = function(d) ifelse(is_leap(d), 366, 365)
        from = day(start); to = day(end)
        from_length = year_length(start); to_length = year_length(end)
    }
    # the rest of the last, incomplete year or month
    # the 31st has no rest in a shorter month
    whole + ifelse(to >= from, (to - from)/to_length, pmax(from_length - from, 0)/from_length + to/to_length)
}

#' age in years, months or days, from the date of birth to another date
#' @param dob a vector of class Date, the date of birth or start date
#' @param end.date a vector of class Date, or one date for all: when the age is of interest, today by default
#' @param units 'years', 'months' or 'days'
#' @param precise TRUE returns also the part of the last year or month, FALSE only whole years or months
#' @return a vector of numbers. NA if a date is missing, or if dob is after end.date (with a message)
#' @examples
#' x = as.Date(c("2011-01-01", "1996-02-29"))
#' ez.age(x, as.Date("2014-11-22"))                      # 3.890411 18.728767
#' ez.age(x, as.Date("2014-11-22"), precise=FALSE)       # 3 18
#' ez.age(x, as.Date("2014-11-22"), units='months')
#' ez.age(x)                                             # until today
#' @seealso \code{\link{difftime}}, \code{\link{ez.date}}, \code{\link{ez.is.date}}, \code{\link{ez.is.date.like}}.
#' In Excel, YEARFRAC is similar
#' @source This function was developed in part from this response on the R-Help mailing list.
#' @author Jason P. Becker from package eeptools (slightly modified by Jerry)
#' @export
ez.age = function(dob, end.date=Sys.Date(), units='years', precise=TRUE){
    end.date = rep_len(end.date, length(dob))
    # age_calc cannot deal with NA
    vapply(seq_along(dob), function(i) {
        if (is.na(dob[i]) || is.na(end.date[i])) return(NA_real_)
        if (dob[i] > end.date[i]) {
            ez.pprint(sprintf('dob: %s > %s. NA generated.',dob[i],end.date[i]),'red')
            return(NA_real_)
        }
        as.numeric(age_calc(dob[i],end.date[i],units,precise))
    }, 0)
}
