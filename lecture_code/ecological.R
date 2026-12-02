
library(nlme)

# mathachieve is a dataset in the nlme package
# Comes from a 1980-1982 study from the National Center
# for Education Statistics
dat <- as.data.frame(MathAchieve)
head(dat)

plot( dat$SES, dat$MathAch )

plot( dat$SES, dat$MEANSES )

# aggregate to school level
library("dplyr")
dat2 <- dat |> group_by( School ) |>
    summarize(
        mean_math = mean( MathAch ),
        mean_ses  = mean( SES )
    ) |>
    as.data.frame()

plot( dat2$mean_ses, dat2$mean_math )


# individual SES regression
summary( lm( MathAch ~ SES, data = dat ) )

# regress at the school level
summary( lm( mean_math ~ mean_ses, data = dat2 ) )

# which one is right? Neither?

# usually better to regress at the individual level, 
# but account for other things
summary( lm( MathAch ~ SES + MEANSES, data = dat ) )

