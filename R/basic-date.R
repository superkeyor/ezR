# dates, times, age

#' moment
#' @description current date,time in string
#' @param format see example or https://www.stat.berkeley.edu/~s133/dates.html
#' @return a string
#' @examples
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

#' convert to date
#' @description convert to date with friendly ori (no need to remember exact origin date)
#' @param x a vector of char or num.
#' \cr a string factor treated as char (ie, using param format), a num factor cannot be processed
#' @param ori one of 'Excel', 'Matlab', 'R', 'SPSS', 'Javascript'. Ignored when x is character
#' @param format specify in date format. Ignored when x is numeric. See examples (cannot have percentage sign here for documentation)
#' @param ... passed to \code{\link{as.Date}}
#' @return a vector
#' @examples
#' # format one of c("%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d", "%m/%d/%Y", "%Y-%m-%d"). %y for two year digits
#' @seealso \code{\link{ez.date}} \code{\link{ez.is.date}} \code{\link{ez.is.date.like}} \code{\link{ez.age}} \code{\link{ez.time}}
#' @export
ez.date = function(x,ori="Excel",format="%m/%d/%Y",...) {
    # from R help as.Date()
    ori = toupper(ori)
    if (is.numeric(x)) {
        # https://stackoverflow.com/a/38472078/2292993
        if (ori=='JAVASCRIPT') {
            # javascript is milliseconds
            return( as.Date(as.POSIXct(x/1000, origin="1970-01-01"), tz="UTC") )
        } else if (ori=='EXCEL') {
            # if (ori=='Excel.Mac') origin="1904-01-01"
            # tested on my mac, seems the same as Excel.Win
            return( as.Date(x,origin="1899-12-30",...) )
        } else if (ori=='MATLAB') {
            return( as.Date(x,origin="1970-01-01",...) - 719529 )
        } else if (ori=='R') {
            return( as.Date(x,origin="1970-01-01",...) )
        } else if (ori=='SPSS') {
            # http://scs.math.yorku.ca/index.php/R:_Importing_dates_from_SPSS
            # 24*60*60=86400
            x = x/86400
            return( as.Date(x,origin = "1582-10-14",...) )
        }
    } else if (is.character(x) | is.factor(x)) {
        return(as.Date(x,format=format,...))
    }
}

#' convert to time
#' @description convert from a time (numeric, character/factor, hms/difftime) to class (chron) times (17:48:00--h:m:s military only) or to class numeric (0.7416667--fractions of a day), call \code{\link[chron]{times}}:
#' \cr \cr SPSS military time (civilian time not supported) specified in date format, 17:48 read into R as 64080 (seconds of a day, foreign package), or as hms/difftime (same as SPSS, haven package), or
#' \cr \cr Excel military/civilian time specified in time format, 5:48:00 PM, 17:48:00 read into R as 0.7416667 (fractions of a day), or
#' \cr \cr Pass directly a string "17:48:00" (format specified by param format)
#' @param x a vector of number or character, hms/difftime
#' @param ori one of 'Excel', 'SPSS' (ignored if x is character)
#' @param format input format, see examples (more formats at \code{\link{strptime}}). ignored if x is numeric/hms
#' @param out.type string, 'numeric' (fractions of a day) or 'times'/'time'
#' @param ... passed to \code{\link[chron]{times}}
#' @return a vector of number (class numeric) or time (class times). class times can be passed to as.character(.), or substr(.,1,5), or as.numeric(.), see more at \code{\link[chron]{chron}} chron stores as a fraction of a day, if you do as.numeric
#' @examples
#' ez.time("5:20:31 am",format="%I:%M:%S %p",out.type="time")  # 5, 05; am AM aM Am OK. %I = 12 hr
#' ez.time("15:32", format="%H:%M",out.type="time")  # 5 05 OK.
#' ez.time("5:2", format="%H:%M",out.type="time")
#' @seealso \code{\link{ez.date}} \code{\link{ez.is.date}} \code{\link{ez.is.date.like}} \code{\link{ez.age}} \code{\link{ez.time}}
#' @export
ez.time = function(x,ori='SPSS',format="%H:%M",out.type='numeric',...) {
    if (is.numeric(x)) {
        if (ori=='SPSS') {
            if (out.type %in% c('time','times')) {
                # https://stackoverflow.com/a/39208186/2292993
                result = chron::times(x/(24*60*60),...)
            }
            if (out.type=='numeric') {
                result = x/(24*60*60)  # SPSS stores as seconds of a day
            }
        }
        if (ori=='Excel') {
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

#' check if a vector is already stored as a date type
#' @param x a vector, no need to specify date formats
#' @return a single T/F (not vectorized). If x is a date, is.numeric(x) is FALSE.
#' @examples
#' mydate = c("10/11/2012","10/12/2012")
#' # format one of c("%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d", "%m/%d/%Y", "%Y-%m-%d"). %y for two year digits
#' mydate = as.Date(mydate,format = "%m/%d/%Y")  # "2012-10-11" "2012-10-12"
#' ez.is.date(mydate)  # T
#' @seealso \code{\link{ez.date}} \code{\link{ez.is.date}} \code{\link{ez.is.date.like}} \code{\link{ez.age}} \code{\link{ez.time}}
#' @export
ez.is.date = function(x) {
    # https://stackoverflow.com/a/37062951/2292993
    return( inherits(x, 'Date') )
}

#' check if a vector of char, number is convertiable to date type
#' @description check if a vector of char, number is convertiable to date type as.Date(as.character(x), format)
#' @param x a vector of char, number
#' @param format specify date format. see examples
#' @param ... other parameters passed to as.Date(...)
#' @return a vector of T/F (vectorized because of is.na() used).
#' @examples
#' mydate = c("10/11/2012","10-12-2012", 345)
#' # format one of c("%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d", "%m/%d/%Y", "%Y-%m-%d"). %y for two year digits
#' ez.is.date.like(mydate, format = "%m/%d/%Y")  # T F F
#' @seealso \code{\link{ez.date}} \code{\link{ez.is.date}} \code{\link{ez.is.date.like}} \code{\link{ez.age}} \code{\link{ez.time}}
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

#' function to calculate age from date of birth
#' @description This function calculates age in days, months, or years from a
#' date of birth to another arbitrary date. This returns a numeric vector in
#' the specified units.
#' @param dob a vector of class \code{Date} representing the date of birth/start date
#' @param end.date a vector of class Date representing the when the observation's
#' age is of interest, defaults to current date.
#' @param units character, which units of age should be calculated? allowed values are
#' days, months, and years
#' @param precise logical indicating whether or not to calculate with leap year
#' and leap second precision. If F, returns an integer.
#' @return A numeric vector of ages the same length as the dob vector (if dob or end.date is NA, return NA as well--I hacked this)
#' @examples
#' x <- as.Date(c("2011-01-01", "1996-02-29"))
#' age(x[1],x[2], units = "years")  # 3.893151 18.731507
#' floor(age(x[1],x[2], units = "years")) # 3 18
#'
#' a <- as.Date(seq(as.POSIXct('1987-05-29 018:07:00'), len=26, by="21 day"))
#' b <- as.Date(seq(as.POSIXct('2002-05-29 018:07:00'), len=26, by="21 day"))
#' age <- age(a, units='years')
#' age
#' age <- age(a, units='months')
#' age
#' age <- age(a, as.Date('2005-09-01'))
#' age
#' @seealso See also \code{\link{difftime}} which this function uses and mimics
#' some functionality but at higher unit levels.  \code{\link{ez.date}} \code{\link{ez.is.date}} \code{\link{ez.is.date.like}} \code{\link{ez.age}}
#' may be like the Excel funciton: YEARFRAC
#' @source This function was developed in part from this response on the R-Help mailing list.
#' @author Jason P. Becker from package eeptools (sligthly modified by Jerry)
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
