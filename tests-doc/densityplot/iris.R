library(data.table)
iris.long <- melt(data.table(iris),id="Species")
library(lattice)
densityplot(~value|variable,iris.long,groups=Species,scales="free")
