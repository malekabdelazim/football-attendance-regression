# This function is called by pairs to write the correlation on the 
#  lower diagonal of the plot matrix
panel.cor <- function(x, y, digits = 2, prefix = "", cex.cor, ...)
{
    par(usr = c(0, 1, 0, 1))
    r <- abs(cor(x, y,use="pairwise.complete.obs"))
    txt <- format(c(r, 0.123456789), digits = digits)[1]
    txt <- paste0(prefix, txt)
    if(missing(cex.cor)) cex.cor <- 0.8/strwidth(txt)
    text(0.5, 0.5, txt, cex = cex.cor * r)
}

# Example:
# if(!require("carData")) install.packages("carData")
# pairs(UN,lower.panel = panel.cor,gap=0,pch=19,main="Plot Matrix of the UN Data")


