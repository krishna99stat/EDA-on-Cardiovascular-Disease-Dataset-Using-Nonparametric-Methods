
rawdata = read.csv("C:\\Users\\rahul\\OneDrive\\Desktop\\cardio_train.csv",sep=';')
Data=subset(rawdata, rawdata$ap_hi >= 60 & rawdata$ap_hi<=250 & rawdata$ap_lo >= 50 & rawdata$ap_lo<=130 & rawdata$weight>=40 & rawdata$weight<=150 & rawdata$height>=120 & rawdata$height<=200)
Data$id = seq(1,dim(Data)[1],1)

# Changing the datatype to factor for categorical features
Data$gender=as.factor(Data$gender)
Data$cholesterol=as.factor(Data$cholesterol)
Data$gluc=as.factor(Data$gluc)
Data$smoke=as.factor(Data$smoke)
Data$alco=as.factor(Data$alco)
Data$active=as.factor(Data$active)
Data$cardio=as.factor(Data$cardio)

# Checking for missing values in the data
sum(is.na(Data))

# Converting the age in years
Data$age = (Data$age)/365

dim(Data)
set.seed(516)
data=Data[sample(nrow(Data), 5000), ]
#________________________________________________________________________________________________________________________________

# Working with continuous variables

## First we split the dataset according to the presence or absence of cardiovascular disease 
## and study the distributional behaviours of the continuous variables from different aspects

p=split(data,data$cardio)
data_cardio = data.frame(p[2])
data_noncardio = data.frame(p[1])
colnames(data_cardio)=colnames(data)
colnames(data_noncardio)=colnames(data)
#################################################################################################################




# Variable : AGE
#-------------------------#



library(ggplot2)

pl=ggplot(data, aes(x=age)) + geom_histogram(color="brown", fill="#EFC000FF",alpha=0.4,binwidth=1.5)
pl + ggtitle("Bar Diagram for variable age")+
  theme(plot.title = element_text(hjust = 0.5))+theme(plot.title = element_text(size = 20))
pl

p3 <- ggplot(data, aes(x=age)) + 
  geom_density(color="brown", fill="#EFC000FF",alpha=0.4)+geom_vline(aes(xintercept=median(age)),
                                                                     color="brown", linetype="dashed", size=1)
p3 + ggtitle("Frequency Curve for variable age")+
  theme(plot.title = element_text(hjust = 0.5))+theme(plot.title = element_text(size = 20))
p3


# checking for normality by K-S test
t1_1=ks.test(data$age,"pnorm",mean=mean(data$age),sd=sd(data$age))
#t1_2 = ks.test(data$age,"pnorm",mean=mean(data$age),sd=sd(data$age),alternative='g')
#t1_3 = ks.test(data$age,"pnorm",mean=mean(data$age),sd=sd(data$age),alternative='l')
t1_1
#t1_2
#t1_3


# kono comment kora gelo na except je normal noy

#confidence interval for median age using sign test

library(PASWR2)
t2_1=SIGN.test(data$age,md = 0,alternative = "two.sided",conf.level = 0.95)
t2_2=SIGN.test(data_cardio$age,md = 0,alternative = "two.sided",conf.level = 0.95)
t2_3=SIGN.test(data_noncardio$age,md = 0,alternative = "two.sided",conf.level = 0.95)

print(t2_1$conf.int) #asymptotic interval , tinte conf int i same aschhe karon duplicate value achhe
print(t2_2$conf.int)
print(t2_3$conf.int)


#confidence interval for median age using Wilcoxon signed rank test

library(stats) 
t3_1=wilcox.test(data$age, y = NULL,
                 alternative = "two.sided",mu = 0, 
                 paired = FALSE, exact = NULL, correct = TRUE,
                 conf.int = TRUE, conf.level = 0.95,
                 tol.root = 1e-4, digits.rank = Inf)
t3_2=wilcox.test(data_cardio$age, y = NULL,
                 alternative = "two.sided",mu = 0, 
                 paired = FALSE, exact = NULL, correct = TRUE,
                 conf.int = TRUE, conf.level = 0.95,
                 tol.root = 1e-4, digits.rank = Inf)
t3_3=wilcox.test(data_noncardio$age, y = NULL,
                 alternative = "two.sided",mu = 0, 
                 paired = FALSE, exact = NULL, correct = TRUE,
                 conf.int = TRUE, conf.level = 0.95,
                 tol.root = 1e-4, digits.rank = Inf)
print(t3_1$conf.int) #asymptotic interval 
print(t3_2$conf.int)
print(t3_3$conf.int) # Also comment that the bounds provided by WSR test is better.

# Wald Wolfowitz run test kora jachhena



# Checking SD s before performing Location test
sd(p$'0'$age)
sd(p$'1'$age)

   # null rejected at 5% l.o.s

# Wilcoxon Rank Sum test
t5_1=wilcox.test(x=data_noncardio$age, y=data_cardio$age ,
                 alternative = "two.sided",digits.rank = Inf,
                 mu = 0, paired = FALSE, exact = NULL, correct = TRUE)
t5_2=wilcox.test(x=data_noncardio$age, y=data_cardio$age ,
                 alternative = "less",digits.rank = Inf,
                 mu = 0, paired = FALSE, exact = NULL, correct = TRUE)
t5_3=wilcox.test(x=data_noncardio$age, y=data_cardio$age ,
                 alternative = "greater",digits.rank = Inf,
                 mu = 0, paired = FALSE, exact = NULL, correct = TRUE)
print(t5_1) #alt accepted i.e. not equal dist.
print(t5_2) #alt accepted i.e. Y=X-theta and alt is theta<0 i.e. Y>X ???? 
print(t5_3) #null accepted i.e. Y<X ????

# Two sample K-S test
library(fBasics)
t6=ks2Test(x=data_noncardio$age, y=data_cardio$age)
print(t6)  #both sided : null rejected; greater : null rejected; less : null accepted (in terms of DF)

##########################################################################################################################


# Variable : Weight
#-------------------------#



library(ggplot2)

ggplot(data, aes(x=weight)) + geom_histogram(color="brown", fill="#EFC000FF",alpha=0.4,binwidth=1.5)

p1 <- ggplot(data, aes(x=weight)) + 
  geom_density(color="brown", fill="#EFC000FF",alpha=0.4)+geom_vline(aes(xintercept=median(weight)),
                                                                     color="brown", linetype="dashed", size=1)
p1


# checking for normality by K-S test
T1_1=ks.test(data$weight,"pnorm",mean=mean(data$weight),sd=sd(data$weight))
T1_2 = ks.test(data$weight,"pnorm",mean=mean(data$weight),sd=sd(data$weight),alternative='g')
T1_3 = ks.test(data$weight,"pnorm",mean=mean(data$weight),sd=sd(data$weight),alternative='l')
T1_1
T1_2
T1_3



#confidence interval for median age using sign test

library(PASWR2)
T2_1=SIGN.test(data$weight,md = 0,alternative = "two.sided",conf.level = 0.95)
T2_2=SIGN.test(data_cardio$weight,md = 0,alternative = "two.sided",conf.level = 0.95)
T2_3=SIGN.test(data_noncardio$weight,md = 0,alternative = "two.sided",conf.level = 0.95)

print(T2_1$conf.int) 
print(T2_2$conf.int)
print(T2_3$conf.int)


#confidence interval for median age using Wilcoxon signed rank test

library(stats)
T3_1=wilcox.test(data$weight, y = NULL,
                 alternative = "two.sided",mu = 0, 
                 paired = FALSE, exact = NULL, correct = TRUE,
                 conf.int = TRUE, conf.level = 0.95,
                 tol.root = 1e-4, digits.rank = Inf)
T3_2=wilcox.test(data_cardio$weight, y = NULL,
                 alternative = "two.sided",mu = 0, 
                 paired = FALSE, exact = NULL, correct = TRUE,
                 conf.int = TRUE, conf.level = 0.95,
                 tol.root = 1e-4, digits.rank = Inf)
T3_3=wilcox.test(data_noncardio$weight, y = NULL,
                 alternative = "two.sided",mu = 0, 
                 paired = FALSE, exact = NULL, correct = TRUE,
                 conf.int = TRUE, conf.level = 0.95,
                 tol.root = 1e-4, digits.rank = Inf)
print(T3_1$conf.int) #asymptotic interval 
print(T3_2$conf.int)
print(T3_3$conf.int) 

# Wald Wolfowitz run test kora jachhena



# Checking SD s before performing Location test
sd(p$'0'$weight)
sd(p$'1'$weight)

# Mann-Whitney U test(Fy=Fx vs not equal to)

library(sjstats)
T4_1 = mwu(data,weight,cardio)
T4_1  

# Wilcoxon Rank Sum test (both sided)
T5_1=wilcox.test(x=data_noncardio$weight, y=data_cardio$weight ,
                 alternative = "two.sided",digits.rank = Inf,
                 mu = 0, paired = FALSE, exact = NULL, correct = TRUE)
T5_2=wilcox.test(x=data_noncardio$weight, y=data_cardio$weight ,
                 alternative = "less",digits.rank = Inf,
                 mu = 0, paired = FALSE, exact = NULL, correct = TRUE)
T5_3=wilcox.test(x=data_noncardio$weight, y=data_cardio$weight ,
                 alternative = "greater",digits.rank = Inf,
                 mu = 0, paired = FALSE, exact = NULL, correct = TRUE)
print(T5_1) #alt accepted i.e. not equal dist.
print(T5_2) #alt accepted i.e. Y=X-theta and alt is theta<0 i.e. Y>X ???? 
print(T5_3) #null accepted i.e. Y<X ????

# Two sample K-S test
library(fBasics)
T6=ks2Test(x=data_noncardio$weight, y=data_cardio$weight)
print(T6)  #both sided : null rejected; greater : null rejected; less : null accepted (in terms of EDF)
#######################################################################################################################

# The same set of tests can be performed for the variables height, ap_hi or ap_lo 
# for two groups cardio and non cardio.

#______________________________________________________________________________________________________________________________________

# Section for location and scale tests:
#################################################


# Now suppse I am interested to see whether there is any effective location shift in systolic bp(ap_hi)
# and diastolic bp(ap_lo) for the cardio and non cardio patients

library("dplyr")

mu <- data %>% 
  group_by(cardio) %>%
  summarise(grp.median = median(ap_hi))

a=ggplot(data, aes(x=ap_hi, fill=cardio))
a + geom_density(aes(fill = cardio), alpha = 0.3) +
  geom_vline(aes(xintercept = grp.median, color = cardio),
             data = mu, linetype = "dashed", size = 1) +
  scale_color_manual(values = c("#868686FF", "#EFC000FF"))+
  scale_fill_manual(values = c("#868686FF", "#EFC000FF"))+xlim(min(data$ap_hi),max(data$ap_hi))



mu2 <- data %>% 
  group_by(cardio) %>%
  summarise(grp.median = median(ap_lo))

a2=ggplot(data, aes(x=ap_lo, fill=cardio))
a2 + geom_density(aes(fill = cardio), alpha = 0.3) +
  geom_vline(aes(xintercept = grp.median, color = cardio),
             data = mu2, linetype = "dashed", size = 1) +
  scale_color_manual(values = c("#868686FF", "#EFC000FF"))+
  scale_fill_manual(values = c("#868686FF", "#EFC000FF"))+xlim(min(data$ap_lo),max(data$ap_lo))



# VanderWaerden test

sd(data_cardio$ap_hi)
sd(data_noncardio$ap_hi)
sd(data_cardio$ap_lo)
sd(data_noncardio$ap_lo)


library(DescTools)
t7_1=VanWaerdenTest(list(data_cardio$ap_hi,data_noncardio$ap_hi)) 
t7_2=VanWaerdenTest(list(data_cardio$ap_lo,data_noncardio$ap_lo))
t7_1
t7_2

#null rejected
#both sided chhara baki gulo para gelo na, fn likhte gele chap



# Scale tests :



data_cardio_ap_hi_centred=data_cardio$ap_hi-median(data_cardio$ap_hi)
data_noncardio_ap_hi_centred=data_noncardio$ap_hi-median(data_noncardio$ap_hi)
data_cardio_ap_lo_centred=data_cardio$ap_lo-median(data_cardio$ap_lo)
data_noncardio_ap_lo_centred=data_noncardio$ap_lo-median(data_noncardio$ap_lo)


# Mood's test

t8_1=mood.test(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred,alternative = "two.sided")
t8_2=mood.test(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred,alternative = "greater")
t8_3=mood.test(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred,alternative = "less")
print(t8_1)
print(t8_2)
print(t8_3)

t9_1=mood.test(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred,alternative = "two.sided")
t9_2=mood.test(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred,alternative = "greater")
t9_3=mood.test(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred,alternative = "less")
print(t9_1)
print(t9_2)
print(t9_3)

# Conclusion cardio der variability besi for both ap_hi and ap_lo 

# Freund Ansari Bradley test

t10_1=ansari.test(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred,alternative = "two.sided")
t10_2=ansari.test(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred,alternative = "greater")
t10_3=ansari.test(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred,alternative = "less")
print(t10_1)
print(t10_2)
print(t10_3)
# Conclusion cardio der variability besi for ap_hi

t11_1=ansari.test(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred,alternative = "two.sided")
t11_2=ansari.test(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred,alternative = "greater")
t11_3=ansari.test(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred,alternative = "less")
print(t11_1)
print(t11_2)
print(t11_3)      

# Conclusion noncardio der variability besi for ap_lo (but sd cardio der besi)----not satisfactory outcome
# 2nd test tae null er against e evidence beshi than 3rd er ta

# Siegel Tukey test

library(DescTools)

t12_1=SiegelTukeyTest(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred, adjust.median = T,
                      alternative = "two.sided",
                      mu = 0, exact = NULL, correct = TRUE, conf.int = FALSE,
                      conf.level = 0.95)
t12_2=SiegelTukeyTest(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred, adjust.median = T,
                      alternative = "g",
                      mu = 0, exact = NULL, correct = TRUE, conf.int = FALSE,
                      conf.level = 0.95)
t12_3=SiegelTukeyTest(data_cardio_ap_hi_centred, data_noncardio_ap_hi_centred, adjust.median = T,
                      alternative = "l",
                      mu = 0, exact = NULL, correct = TRUE, conf.int = FALSE,
                      conf.level = 0.95)
print(t12_1)
print(t12_2)
print(t12_3)


t13_1=SiegelTukeyTest(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred, adjust.median = T,
                      alternative = "two.sided",
                      mu = 0, exact = NULL, correct = TRUE, conf.int = FALSE,
                      conf.level = 0.95)
t13_2=SiegelTukeyTest(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred, adjust.median = T,
                      alternative = "g",
                      mu = 0, exact = NULL, correct = TRUE, conf.int = FALSE,
                      conf.level = 0.95)
t13_3=SiegelTukeyTest(data_cardio_ap_lo_centred, data_noncardio_ap_lo_centred, adjust.median = T,
                      alternative = "l",
                      mu = 0, exact = NULL, correct = TRUE, conf.int = FALSE,
                      conf.level = 0.95)
print(t13_1)
print(t13_2)
print(t13_3)

# Conclusion cardio der variability besi for both ap_hi and ap_lo

#____________________________________________________________________________________________________________________________

# Kruskal Wallis test



# d1
d1=split(data,data$cholesterol)
sd(d1$'1'$ap_hi)
sd(d1$'2'$ap_hi)
sd(d1$'3'$ap_hi)

sd(d1$'1'$ap_lo)
sd(d1$'2'$ap_lo)
sd(d1$'3'$ap_lo)

sd(d1$'1'$weight)
sd(d1$'2'$weight)
sd(d1$'3'$weight)

sd(d1$'1'$age)
sd(d1$'2'$age)
sd(d1$'3'$age)


#t14_1 = kruskal.test(ap_hi ~ cholesterol,data = data)
#t14_2 = kruskal.test(ap_lo ~ cholesterol,data = data)
#t14_3 = kruskal.test(weight ~ cholesterol,data = data)
#t14_4 = kruskal.test(age ~ cholesterol,data = data)
#print(t14_1)
#print(t14_2)
#print(t14_3)
#print(t14_4)



# d2
d2=split(data,data$gluc)
sd(d2$'1'$ap_hi)
sd(d2$'2'$ap_hi)
sd(d2$'3'$ap_hi)

sd(d2$'1'$ap_lo)
sd(d2$'2'$ap_lo)
sd(d2$'3'$ap_lo)

sd(d2$'1'$weight)
sd(d2$'2'$weight)
sd(d2$'3'$weight)

sd(d2$'1'$age)
sd(d2$'2'$age)                 ##### Jodi mone hoy, freq curve plot kora jay
sd(d2$'3'$age)



t14_1 = kruskal.test(ap_hi ~ gluc,data = data)
t14_2 = kruskal.test(ap_lo ~ gluc,data = data)
t14_3 = kruskal.test(weight ~ gluc,data = data)
t14_4 = kruskal.test(age ~ gluc,data = data)
print(t14_1)
print(t14_2)
print(t14_3)
print(t14_4)

#___________________________________________________________________________________________________________________


# Test for association


# Spearman's Rank Correlation Coefficient


# ht vs wt

t15_1 = cor.test(data$height, data$weight, method = "spearman",alternative = "t")
t15_2 = cor.test(data$height, data$weight, method = "spearman",alternative = "g")
t15_3 = cor.test(data$height, data$weight, method = "spearman",alternative = "l")
print(t15_1)
print(t15_2)
print(t15_3)


# ap_hi vs wt

t16_1 = cor.test(data$ap_hi, data$weight, method = "spearman",alternative = "t")
t16_2 = cor.test(data$ap_hi, data$weight, method = "spearman",alternative = "g")
t16_3 = cor.test(data$ap_hi, data$weight, method = "spearman",alternative = "l")
print(t16_1)
print(t16_2)
print(t16_3)

# ap_lo vs wt

t17_1 = cor.test(data$ap_lo, data$weight, method = "spearman",alternative = "t")
t17_2 = cor.test(data$ap_lo, data$weight, method = "spearman",alternative = "g")
t17_3 = cor.test(data$ap_lo, data$weight, method = "spearman",alternative = "l")
print(t17_1)
print(t17_2)
print(t17_3)



# Kendall,s Tau 

# ht vs wt 

t18_1 = cor.test(data$weight, data$height, method = "kendall",alternative = "t")
t18_2 = cor.test(data$weight, data$height, method = "kendall",alternative = "g")
t18_3 = cor.test(data$weight, data$height, method = "kendall",alternative = "l")
print(t18_1)
print(t18_2)
print(t18_3)


# ap_hi vs wt

t19_1 = cor.test(data$weight, data$ap_hi, method = "kendall",alternative = "t")
t19_2 = cor.test(data$weight, data$ap_hi, method = "kendall",alternative = "g")
t19_3 = cor.test(data$weight, data$ap_hi, method = "kendall",alternative = "l")
print(t19_1)
print(t19_2)
print(t19_3)

# ap_lo vs wt

t20_1 = cor.test(data$weight, data$ap_lo, method = "kendall",alternative = "t")
t20_2 = cor.test(data$weight, data$ap_lo, method = "kendall",alternative = "g")
t20_3 = cor.test(data$weight, data$ap_lo, method = "kendall",alternative = "l")
print(t20_1)
print(t20_2)
print(t20_3)



