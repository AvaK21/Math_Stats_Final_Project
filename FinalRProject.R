# Data from "Effect of Server Posture on Restaurant Tipping"
install.packages("experimentr")
library("experimentr")
library(tidyverse)  
library(sjstats)
library(ggplot2)
 


# Why are you interested in the data?  
# The title may be wonder if there is a relationship between if the server is crouching versus tip.

# Where did you get it?  
# https://vincentarelbundock.github.io/Rdatasets/datasets.html
# The website Dr. Holland provided

# Provide a thorough EDA of your data set utilizing appropriate visualizations.  
# What are the natural research questions that emerge after you conduct EDA? 
# What % do people tip?   - did ( and they impact eachother)
#Difference in means between category = crouch and (tip/bill) - did
# Difference of means of bill of credit card or not? - did
# Difference of means of bill of Day/night - did
# recommended tip now is 15-20% in US today, (Of what can tell 15-20% still the range in 1993)



#What statistical techniques do your questions require? What are the results/interpretations? 
# Linear Regression & t-test (Welch test)

# Make an R-script
# with all relevant calculations and visualizations. Document the code appropriately.
# Have others conducted similar tests? 
# Yes, this data is in a textbook. 
  

# What were their results?  
# The study found that there is significant between the server posture and tipping.
# There was no significance between server posture and and bill size

# https://www.academia.edu/12784453/Effect_of_Server_Posture_on_Restaurant_Tipping1 


# What are some ideas for improving your investigations? 
# Learn what restaurant the data was taken from. Get a new data set in the 21st century.



# Organize your results into a 6-8 minute presentation using 
# powerpoint or other professional presentation software. You will be submitting your 
# presentation and your R-file that you used to conduct analysis.




#---- Start of Code ----


data("lynn")

dd <-lynn
str(dd)
help(lynn)

tdata <- lynn %>% mutate(groupsize = factor(groupsize),
                              daytime = factor(daytime, labels = c( "Evening", "Day")),
                              female = factor(female, labels = c("Male", "Female")),
                              crouch = factor(crouch, labels = c("No", "Yes")),
                              paid_by_credit_card = factor(paid_by_credit_card, labels = c("No", "Yes")))
head(dd)

head(tdata)
# the Factor label line up

# EDA
summary(tdata)
# Number between Evening and Day shifts are similar,
# Largest group size is 2
# Bill - 1st to 3rd Q is about $10 difference
# Tip - 1st to 3rd Q is $2 difference
# More Men paying the bill
# Crouch - a little over half didn't
# Most didn't pay by Credit-Card
# Data is from 1993 - expect more using credit-card

par(mfrow = c(1,2))
boxplot(tdata$tip~tdata$groupsize, 
        col = c("red", "orange", "green", "seagreen", "skyblue", "purple", "lightpink"),
                main = "Tip per Group Size", 
                xlab = "Group Size", ylab = "Tip ($)")
boxplot(tdata$bill~tdata$groupsize, col = c("red", "orange", "green", "seagreen", "skyblue", "purple", "lightpink"),
                                            main = "Bill per Group Size",
                                            xlab = "Group Size", ylab = "Bill ($)")
# There is a upwards trend of higher group size, higher bill and tip
# There are several outliers, and visual on the groups that have little data
# Higher outliers on bill, lower outliers on tip

boxplot(tdata$tip~tdata$crouch, col = c("firebrick", "forestgreen"),
                                        main = "Tip and Posture", 
                                        xlab = "Crouch", ylab = "Tip ($)")
boxplot(tdata$bill~tdata$crouch, col = c("firebrick", "forestgreen"),
                                         main = "Bill and Posture", 
                                        xlab = "Crouch", ylab = "Bill ($)")
# Mean of Tip and Bill is higher in crouch than not.
# test if the means are different for the 2 groups -anova or t-test?
pairs(tdata)
# Pairs shows there being a relationship between bill and tip, bill and group size, 
# tip and group size
# rest are the factor variables so pairs isn't the best at showing relationship

#--- EDA over


#----Q1:  What % do people tip? ----
# Mothod: Linear Regression 

#Is there a relationship between bill and tip
ggplot(tdata, aes(bill, tip)) +
  geom_point() +
  labs(title="Compare Bill and Tip Size")


#       x            y
#y    x
model <- lm(tip~bill, data = tdata)
summary(model)
# 0.117225   % is what ppl will tip, not the 20%,   
# (Intercept) 0.342758   0.153888   2.227   0.0275 *  
#  bill        0.117225   0.006294  18.626   <2e-16 ***
#  ---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Residual standard error: 0.8548 on 146 degrees of freedom
#Multiple R-squared:  0.7038,	Adjusted R-squared:  0.7018 - about 70.38 % of variation is represented with this relationship
# The Q-Q is still heavy tailed
rmse(model)
# 0.8489959 - can predict with about 85 cents
par(mfrow=c(2,2))
plot(model)
# Outliers: 106 and 79 and 29
tdata[106,]  # Tipped over 11%
tdata[79,]   # Tipped under 11%
tdata[29,]   # Tipped 0

# Q-Q - indicates mostly normal residuals, but have some heavy outliers
# Non constant variance of the Residuals vs Fitted

ggplot(tdata, aes(bill, tip)) +
  geom_point() +
  labs(title="Compare Bill and Tip Size")+
  geom_abline(intercept = 0.342758, slope = 0.117225, linetype = 2, col = "blue")

# Based on the data, if the bill is $0  ( tip is $0.34), the tip is (bill)*(.1172) +$0.34
# Conclusion people are NOT tipping the recommended 15-20%

#---- Difference in means between category = crouch and (tip/bill) ----

# Method: t-test (Welch  Two-sample test - not assuming equal variance)
t.test(tip ~crouch, data = tdata)
# p-value 0.0047 < 0.05 
# Ho is rejected, there is significance between tip and crouching
# Crouch - has higher mean
#  mean in group No mean in group Yes 
#            2.557975          3.276377

t.test(bill ~crouch, data = tdata)
# p-value 0.6439 > 0.05
# Ho can not be rejected of there is no significance 
#between server crouching and bill amount

#Conclusion: crouch impacts the tip to be higher and doesn't impact the bill

#---- Difference of means of bill of credit card or not? ----
t.test(bill ~paid_by_credit_card, data = tdata)
# p-value:0.0027 < 0.05 
#     mean    No                 Yes
#          19.43436          25.79278 
# More is spent when using a credit_card
t.test(tip ~paid_by_credit_card, data = tdata)
# p-value <0.001 <0.05
#  mean in group No mean in group Yes 
#           2.413404          3.727593 

# Conclusion: # More is spent when using a credit_card in bill and tip


# Difference of means of bill of Day/night
t.test(bill ~daytime, data = tdata)
# p-value 0.521
t.test(tip ~daytime, data = tdata)
# p-value = 0.8126

# Conclusion: Time of day doesn't impact size of bill or tip
# Surprised, because I expected the night time to be significantly higher in cost