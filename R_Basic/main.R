setwd("E:/DSlabs/R_Basic")
cat("Open directory:", getwd(), "> ls\n", list.files(), "\n")

lab1 <- read.table("zipIncome.txt", sep="|", header=TRUE)
print(head(lab1, n=10))
print(summary(lab1))

nlab1 <- lab1[20:22,]
print(head(nlab1))

zip <- nlab1$zip_prefixes
household <- nlab1$meanhouseholdincome
nnlab1 <- data.frame(zip, household)
print(tail(nnlab1))
names(nnlab1) = c("hinc", "rooms")
print(tail(nnlab1))

print(dim(nnlab1))
print(typeof(nnlab1))
print(class(nnlab1))
print(attributes(nnlab1)) 
print(names(nnlab1))

print(cor(lab1))


tellme <- function(x) {
    cat("=== Анализ объекта ===\n")
    cat("typeof():", typeof(x), "\n")
    cat("class():", class(x), "\n")

    if (!is.null(names(x))) {
        cat("names():", names(x), "\n")
    } else {
        cat("names(): NULL\n")
    }

    cat("str():\n")
    str(x)
    cat("======================\n")
}
tellme(1:10)
tellme(mean)
tellme(sum)

rm(nnlab1, nlab1)
save(lab1, file="Lab.Rdata")
rm(lab1)
rm(zip, household)
