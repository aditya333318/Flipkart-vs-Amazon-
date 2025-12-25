# Data Cleaning and Visualisation

# Data Import and Cleaning:

df1 = read.csv(file.choose())
df1$Timestamp = NULL
df1$Name = NULL
df2 = read.csv(file.choose())
names(df1)=names(df2)
colnames(df1)
df1 = df1[(3:(nrow(df1))),]
df1 = df1[(df1$Sex=="Male")|(df1$Sex=="Female"),]
df1$uni_amt=ifelse(df1$Shopping_Frequency=="Yearly",df1$Amt_spend_normally/12,df1$Amt_spend_normally)
df1$Payment = ifelse(df1$payment_method_preference=="Credit Card/ Debit Card","Credit Card / Debit Card",ifelse(df1$payment_method_preference=="Cash on Delivery","Cash On Delivery","Others"))

# Outlier Treatment using winsorization technique:

summary(df1$uni_amt)
## creating upper limit
upper=3000+(1.5*IQR(df1$uni_amt))
upper

## creating lower limit value
lower=650-(1.5*IQR(df1$uni_amt))
lower
# we wont use lower since the value of lower has gone negative indicating that there are no outliers below the mean or first quartile

## upper limit replacement
df1$ot_uni_amt=ifelse(df1$uni_amt>upper,upper,df1$uni_amt)

summary(df1$ot_uni_amt)

boxplot(df1$ot_uni_amt,col="green",main="Outlier Treated Spread of Shopping Amount by People",horizontal = T)
dev.off()

# Basic Analysis:
library("ggplot2")
library("plotrix")
library(viridis)
library(hrbrthemes)

# for the ppt slide of shopping cart
a = df1[df1$ot_uni_amt<2250,]     #95
c = df1[(df1$ot_uni_amt>4500),]   #31
b = length(df1$ot_uni_amt) - nrow(a) - nrow(c)  #9
b
nrow(a)
nrow(c)
table(df1$ot_uni_amt)
table(df1$Sex,df1$Platform_Preference)

ggplot(df1, aes(fill=Sex, y=df1$uni_amt, x=Platform_Preference)) + 
  geom_bar(position="dodge", stat="identity") +scale_fill_viridis(discrete = T, option = "E")+ylab("Amount Spent on Shopping Monthly")
ggsave("Platform_Sexwise.png")
dev.off()

prop.table(table(df1$Platform_Preference))
png("Platform_Frequency.png")
pie3D(table(df1$Platform_Preference),labels = c("Amazon 84%","Flipkart 16%"),col=c("chartreuse","blue"),radius=1.4,main="Platform Preference")
dev.off()

png("Website_App_Preference.png")
xx = barplot(table(df1$Preference_between_app_and_website)[2:3],col="cornflowerblue",main="Preference between App and Website",ylim = c(0,120))
text(x = xx, y = table(df1$Preference_between_app_and_website)[2:3], label = table(df1$Preference_between_app_and_website)[2:3], pos = 3, cex = 1.8, col = "darkblue")
dev.off()

png("Payment_Preference.png")
xx = barplot(table(df1$Payment),col="blueviolet",ylim = c(0,100),main="Payment Preferences")
text(x = xx, y = table(df1$Payment), label = table(df1$Payment), pos = 3, cex = 1.8, col = "magenta")
dev.off()

#xx = barplot(table(d$Platform_Preference),col="deeppink",main="Platform Prefered",ylim = c(0,100))
#text(x = xx, y = table(d$Platform_Preference), label = table(d$Platform_Preference), pos = 3, cex = 1, col = "red")
