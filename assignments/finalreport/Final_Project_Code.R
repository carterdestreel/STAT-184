# 1. read the files
admissions <- read.csv("data/adm2023.csv")
schools <- read.csv("data/HD2023.csv", fileEncoding = "UTF-8-BOM")
print(dim(admissions))
print(dim(schools))

# Keep only the columns I need
admissions <- admissions[c("UNITID", "APPLCN", "ADMSSN")]
schools <- schools[c("UNITID", "INSTNM", "STABBR", "SECTOR")]
str(admissions)
str(schools)

# 2. check school IDs and join the files
print(sum(duplicated(admissions$UNITID)))
print(sum(duplicated(schools$UNITID)))
colleges <- merge(admissions, schools, by = "UNITID")
print(nrow(colleges))
print(table(colleges$SECTOR, useNA = "ifany"))
print(unique(colleges$STABBR))

# 1 is public 2 is priv
colleges <- subset(colleges, SECTOR %in% c(1, 2))
print(nrow(colleges))
# codes that arent us states or dc that I gotta remove
colleges <- subset(colleges, !(STABBR %in% c("PR", "FM", "VI", "GU")))
print(nrow(colleges))

# 3. data cleaning,
print(colSums(is.na(colleges)))
print(subset(colleges, APPLCN == 0 | is.na(ADMSSN)))
colleges <- subset(colleges, APPLCN > 0 & ADMSSN >= 0 & ADMSSN <= APPLCN)
print(nrow(colleges))

# 4. calc the admission rate for each school
colleges$rate <- 100 * colleges$ADMSSN / colleges$APPLCN
colleges$thousands <- colleges$APPLCN / 1000
print(summary(colleges$APPLCN))
print(summary(colleges$rate))
print(table(colleges$SECTOR))

# 5. grouping shools by number of applicants
colleges$group <- cut(colleges$APPLCN,
                      breaks = c(0, 5000, 10000, 20000, 40000, Inf),
                      labels = c("Under 5", "5 to <10", "10 to <20", "20 to <40", "40+"),
                      right = FALSE)
averages <- tapply(colleges$rate, colleges$group, mean)
print(table(colleges$group))
print(round(averages, 1))

par(mar = c(4, 4.5, 1, 1), las = 1)
bars <- barplot(averages, col = "lightblue", ylim = c(0, 100),
                xlab = "Applicants (thousands)", ylab = "Average admission rate (%)")
text(bars, averages + 5, paste0(round(averages, 1), "%"))

# Comparing the two pa colleges
print(subset(colleges, INSTNM %in% c("Dickinson College", "Widener University")))

# 6. making a line of best fit
model <- lm(rate ~ thousands, data = colleges)
print(summary(model))

par(mar = c(4, 4.5, 1, 1), las = 1)
plot(colleges$thousands, colleges$rate, pch = 16, cex = 0.5,
     xlab = "Applicants (thousands)", ylab = "Admission rate (%)")
abline(model, col = "blue", lwd = 2)

# check the model, especially the college with the most applicants
colleges$predicted <- fitted(model)
print(range(colleges$predicted))
print(colleges[which.max(colleges$APPLCN), ])
print(mean(abs(colleges$rate - colleges$predicted)))
