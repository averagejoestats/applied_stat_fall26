
# loads "fars" object
load("../processed_data/fars.RData")

head(fars)

x <- paste( fars$year, sprintf("%02d",fars$month), sprintf("%02d",fars$day) )
fars$date <- as.Date( x, format = "%Y %m %d" )

date_range <- range( fars$date )

days  <- seq(date_range[1], date_range[2], by = "day")
isdst <- as.POSIXlt(paste(days, "12:00"), tz = "America/Chicago")$isdst

start_dst <- days[c(FALSE,diff(isdst) == 1)]
end_dst <- days[c(FALSE,diff(isdst) == -1)]

years <- sort( unique( fars$year ) )

week_crash <- data.frame(
    year = years,
    before_start = NA,
    after_start = NA,
    before_end = NA,
    after_end = NA
)

for( j in 1:nrow(week_crash)){

    y <- week_crash$year[j]

    # week before start
    dd <- seq( start_dst[j] - 7, start_dst[j] - 1, by = 1 )
    week_crash$before_start[j] <- sum( fars$fatals[ fars$date %in% dd ] )
    
    # week after start
    dd <- seq( start_dst[j], start_dst[j] + 6, by = 1 )
    week_crash$after_start[j] <- sum( fars$fatals[ fars$date %in% dd ] )

    # week before end
    dd <- seq( end_dst[j] - 7, end_dst[j] - 1, by = 1 )
    week_crash$before_end[j] <- sum( fars$fatals[ fars$date %in% dd ] )
    
    # week after end
    dd <- seq( end_dst[j], end_dst[j] + 6, by = 1 )
    week_crash$after_end[j] <- sum( fars$fatals[ fars$date %in% dd ] )
}

t.test( week_crash$after_start - week_crash$before_start )
t.test( week_crash$after_end - week_crash$before_end )


monthday <- format( fars$date, "%m-%d" )
dayofyear <- as.numeric( format( fars$date, "%j" ) )

x <- tapply( fars$fatals, monthday, sum )
xx <- data.frame( monthday = names(x), doy = 1:366, fatalities = x )


plot( 1:366, x )
