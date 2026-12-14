#load our datasets
vgsales <- read.csv("Dataset/vgsales.csv",
                    na.strings = c("", "N/A", "NA"),
                    stringsAsFactors = FALSE)

View(vgsales)
head(vgsales)
tail(vgsales)
dim(vgsales)
colnames(vgsales)
