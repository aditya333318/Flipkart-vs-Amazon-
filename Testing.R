# Testing :

# T-Tests :

# HYP 1:
# H0 : Amount spent on shopping is independent of sex.
#      There is no significant difference between the mean shopping amount spent by males and females.
# v/s
# H1 : Amount spent on shopping is dependent on sex.
#      There is difference between the scores before and after the module

t.test(df1$ot_uni_amt~df1$Sex,alternative="two.sided",conf.level=0.95,var.eq=T)
t.test(df1$ot_uni_amt~df1$Sex,mu=0,alternative="two.sided",conf.level=0.99,var.eq=T)

# pvalue = 0.9862
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)
# Therefore, there is no significant difference between the mean shopping amount spent by males and females.

# Chi-Squared Test:

# HYP 2:
# H0 : Preference of Platform is independent of Sex.
# v/s
# H1 : Preference of Platform is not independent of Sex.
a1 = table(df1$Sex=="Male",df1$Platform_Preference)
rownames(a1) = c("Female","Male")
a1
chisq.test(a1)
#fisher.test(a1)

# pvalue = 0.7392
# Hence, do not reject null hypothesis.
# Therefore, Preference Platform is independent of Sex.


chisq.test(table(df1$Preference_between_app_and_website,df1$Platform_Preference))
fisher.test(table(df1$Preference_between_app_and_website,df1$Platform_Preference))

# F-Test:

#H0 : Variability in Rating for Website is same as that of App
# v/s
#H1 : Variances of Rating for Website is not same as that of App

var.test(df1$Rating_interface_of_website,df1$Rating_of_interface_of_app)

# Chi square:
# H0: Payment Methods are independent of late delivery
# v/s
# H1: Payment Methods are not independent of late delivery

aw = table(df1$Payment)
chisq.test(table(df1$Payment)[1:2],table(df1$late_delivery))
fisher.test(table(df1$Payment),table(df1$late_delivery))

#creating subsets
cod=subset(df1,df1$Payment=="Cash On Delivery")
card=subset(df1,df1$Payment=="Credit Card / Debit Card")
ot=subset(df1,df1$Payment=="Others")

chisq.test(table(cod$Payment,cod$late_delivery))
chisq.test(table(card$Payment,card$late_delivery))
chisq.test(table(ot$Payment,ot$late_delivery))


chisq.test(table(df1$shop_according_to_seasons,df1$receival_of_damaged_products))
fisher.test(table(df1$shop_according_to_seasons,df1$receival_of_damaged_products))


t.test(df1$no_of_times_late_delivered~df1$payment_method_preference,conf.level=0.95)

chisq.test(table(df1$Sex,df1$receival_of_damaged_products))
fisher.test(table(df1$payment_method_preference,df1$late_delivery))

chisq.test(table(df1$Payment),table(df1$late_delivery))


var.test(df1$ot_uni_amt,df1$amt_spent_during_sales_shopping)

getwd()
setwd("C:/Users/Dhyan Somaiya/Desktop")
a<-read.csv("Online Shopping Study (Responses).csv")

b<-subset(a,a$What.platform.do.you.prefer.for.shopping..=="Amazon")

c<-subset(a,a$What.platform.do.you.prefer.for.shopping..=="Flipkart")

# Between flipkart website reviews and amazon website reviews
d<-var.test(b$How.would.you.rate.the.interface.of.website.,c$How.would.you.rate.the.interface.of.website.)
# Between flipkart app reviews and amazon app reviews
e<-var.test(b$How.would.you.rate.the.interface.of.the.app..if.used.,c$How.would.you.rate.the.interface.of.the.app..if.used.)
# Between flipkart website reviews and app reviews
var.test(b$How.would.you.rate.the.interface.of.website.,b$How.would.you.rate.the.interface.of.the.app..if.used.)
# Between amazon website reviews and app reviews
var.test(c$How.would.you.rate.the.interface.of.website.,c$How.would.you.rate.the.interface.of.the.app..if.used.)


# other T tests:

# HYP 1:
# H0 : Ratings for secured payment gateway is independent of Platform
#      There is no significant difference between the mean ratings for secured payment gateway with respect to Platform.
# v/s
# H1 : Ratings for secured payment gateway is dependent on Platform.
#      There is difference between the scores before and after the 

t.test(df1$rating_safety_of_payment_gateway~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)
t.test(df1$rating_safety_of_payment_gateway~df1$Platform,mu=0,alternative="two.sided",conf.level=0.99,var.eq=T)

# pvalue = 0.8208
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)
# Therefore, there is no significant difference between the mean ratings for secured payment gateway with respect to Platform.
# More or less, ratings are equal.(Flipkart greater by 0.04)

# HYP 2:
# H0 : Ratings for refund policies is independent of Platform
#      There is no significant difference between the mean ratings for refund policies with respect to Platform.
# v/s
# H1 : Ratings for refund policies is dependent on Platform.
#      There is difference between the mean ratings for refund policies with respect to Platform.

t.test(df1$rating_refund_policies~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)
t.test(df1$rating_refund_policies~df1$Platform,mu=0,alternative="two.sided",conf.level=0.99,var.eq=T)

# pvalue = 0.07087
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean ratings for refund policies with respect to Platform.
# More or less, the refund policies have equal ratings.(amazon greater by 0.379)


# HYP 3:
# H0 : Ratings for return policies is independent of Platform
#      There is no significant difference between the mean ratings for return policies with respect to Platform.
# v/s
# H1 : Ratings for return policies is dependent on Platform.
#      There is difference between the mean ratings for return policies with respect to Platform.

t.test(df1$rating_return_policies~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)
t.test(df1$rating_return_policies~df1$Platform,mu=0,alternative="two.sided",conf.level=0.99,var.eq=T)

# pvalue = 0.0009906
# Hence, reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean ratings for return policies with respect to Platform.
# Return policies are better for Amazon(by 0.5734)


# HYP 4:
# H0 : Ratings for support response time is independent of Platform
#      There is no significant difference between the mean ratings for support response time with respect to Platform.
# v/s
# H1 : Ratings for support response time is dependent on Platform.
#      There is difference between the mean ratings for support response time with respect to Platform.

t.test(df1$rating_support_response_time~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)
t.test(df1$rating_support_response_time~df1$Platform,mu=0,alternative="two.sided",conf.level=0.99,var.eq=T)

# pvalue = 0.6415
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean ratings for support response time with respect to Platform.
# More or less, support response ratings are equal.(Amazon greater by 0.1)


# HYP 5:
# H0 : Ratings for interface of website is independent of Platform
#      There is no significant difference between the mean ratings for interface of website with respect to Platform.
# v/s
# H1 : Ratings for interface of website is dependent on Platform.
#      There is difference between the mean ratings for interface of website with respect to Platform.

t.test(df1$Rating_interface_of_website~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)

# pvalue = 0.9277
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean ratings for interface of website with respect to Platform.



# HYP 6:
# H0 : Ratings for interface of app is independent of Platform
#      There is no significant difference between the mean ratings for interface of app with respect to Platform.
# v/s
# H1 : Ratings for interface of website is dependent on Platform.
#      There is difference between the mean ratings for interface of app with respect to Platform.

t.test(df1$Rating_of_interface_of_app~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)

# pvalue = 0.9696
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean ratings for interface of app with respect to Platform.


# HYP 7:
# H0 : Late Deliveries are independent of Platform
#      There is no significant difference between the mean frequency of late delivery  with respect to Platform.
# v/s
# H1 : Late Deliveries are dependent on Platform.
#      There is difference between the mean frequency of late delivery with respect to Platform.

t.test(df1$no_of_times_late_delivered~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)

# pvalue = 0.3779
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean frequency of late deliveries with respect to Platform.
# Mean of frequency of late delivery: Amazon-2.3,Flipkart-0.84


# HYP 8:
# H0 : Incorrect Deliveries are independent of Platform
#      There is no significant difference between the mean frequency of incorrect delivery  with respect to Platform.
# v/s
# H1 : Incorrect Deliveries are dependent on Platform.
#      There is difference between the mean frequency of incorrect delivery with respect to Platform.

t.test(df1$frequency_of_incorrect_delivery~df1$Platform,mu=0,alternative="two.sided",conf.level=0.95,var.eq=T)

# pvalue = 0.1243
# Hence, do not reject null hypothesis.(in both cases, alpha as 5% and alpha as 1%)(but reject H0 at alpha as 10%)
# Therefore, there is no significant difference between the mean frequency of incorrect deliveries with respect to Platform.
# Mean of frequency of incorrect delivery: Amazon-0.469, Flipkart-1.272

