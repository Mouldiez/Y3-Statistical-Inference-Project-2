#a
#read in csv 
df = read.csv("Beer_Gender_2026.csv")
df

#summary statistics 
#as variables are categorical they need to be encoded (treated as numerical) in order to get summary stats
df$Gender <- factor(df$Gender)
df$Brand <- factor(df$Brand)

summary(df)


#as both variables are categorical, i'll plot a bar chart
table = table(df) #frequency table for the counts of the different beers per gender
barplot(table, beside = TRUE, main = "Bar chart of preferred beers") #bar chart to show what the frequency table represents
legend("topright", c("Males","Females"), pch = c(19,19), col = c("black","grey"))


#now will do seperate bar charts and summary stats
#males
males <- subset(df, df$Gender ==1)
summary(males)
malestable = table(males)
barplot(malestable, main = "Males preferred beer")

#females
females <- subset(df, df$Gender ==2)
summary(females)
femalestable = table(females)
barplot(femalestable, main = "Females preferred beer")



#b Hypothesis testing
#expected frequency is 40 because 200/5. 5 for the 5 different brands of beer.
expectedfreq= nrow(df)/5

#ratio test statistic
table(df$Brand) # these are the observed frequencies of beer

D = 2*(63*log(63/40)+30*log(30/40)+23*log(23/40)+48*log(48/40)+36*log(36/40))
#D = 24.43643

#pvalue
pchisq(q = D , df = 4, lower.tail = FALSE)
# p value = 6.529339e-05



#c)
#my expected frequency values are handwritten and also in the denominator of the logs in the test statistic calculation. I don't know an efficient way to calculate this using code, sorry.

#test statistic
malesexpected = 40*log(40/34.02)+17*log(17/16.2)+16*log(16/12.42)+18*log(18/25.92)+17*log(17/19.44)
femalesexpected = 23*log(23/28.98)+13*log(13/13.8)+ 7*log(7/10.58)+30*log(30/22.08)+19*log(19/16.56)
D = 2*(malesexpected+femalesexpected)
#D = 10.65906
#p value
pchisq(q = D , df = 4, lower.tail = FALSE)
#P value = 0.0306751
