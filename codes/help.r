
install.packages("devtools")
devtools::install_github("r-lib/lobstr")

library(lobstr)

## APPLY
x <- cbind(x1 = 3, x2 = c(4:1, 2:5))
apply(x, 2, mean)
     
## change value (lookup tables)
x <- c("m", "f", "u", "f", "f", "m", "m")
lookup <- c(m = "Male", f = "Female", u = NA)
unname(lookup[x])

## Lists all the external dependencies of a function
f <- function() x + 1
codetools::findGlobals(f)

## useful little functions
- match()
- sample()
- order() # x[order(x)]
- which()
- exists("variable-name")



