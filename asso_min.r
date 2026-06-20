library(skimr)
library(DataExplorer)
library(dplyr)
library(ggplot2)
library(scales)
library(car)
library(rstatix)
library(tidyr) 
main_df = read.table("C:/Users/Sarang/Downloads/marketing_campaign.csv", sep = "\t", header = T)
main_df=data.frame(main_df)

plot_intro(main_df,title='main_df dataset')

skim(main_df)
head(main_df,4)
plot_bar(main_df,ncol=2)

main_df = main_df %>% select(-c(Z_CostContact,Z_Revenue))
ggplot(main_df, aes(x=Income)) +
  geom_density(color="darkblue", fill="lightblue") + 
  theme_bw()

main_df$Income[is.na(main_df$Income)]=median(main_df$Income,na.rm=T)

main_df = main_df %>% 
  mutate(Education = replace(Education, Education == '2n Cycle','Master'))

main_df = main_df %>%
  mutate(Marital_Status=replace(Marital_Status, Marital_Status == 'Alone' | 
                                  Marital_Status == 'Absurd' | Marital_Status == 'YOLO' | 
                                  Marital_Status == 'Widow' | 
                                  Marital_Status == 'Divorced','Single')) %>%
  mutate(Marital_Status=replace(Marital_Status, Marital_Status == 'Married' | 
                                  Marital_Status == 'Together','In Relationship'))

current_date= Sys.Date()
current_year = format(current_date,format="%Y")
current_year = as.integer(current_year)

main_df = main_df %>% mutate(Age = 2022- Year_Birth) %>% select(- Year_Birth)

main_df = main_df %>% mutate(Age_Range = if_else(Age <= 16,"Children",
                                                 if_else(17 <= Age & Age <= 30,"Youth",
                                                         if_else(30 < Age & Age <= 45,"Middle Aged","Old"))))

main_df = main_df %>%
  mutate(Total_Spent = MntWines + MntFruits + MntMeatProducts + MntFishProducts + MntSweetProducts + 
           MntGoldProds)

main_df = main_df %>%
  mutate(Total_Purchases = NumWebPurchases + NumCatalogPurchases + NumStorePurchases + 
           NumDealsPurchases)

main_df = main_df %>% separate(Dt_Customer,c('Date','Month','Year'),sep="-") %>% 
  select(- c('Month','Date')) %>%
  rename(Enrollment_Year = Year)

main_df['Enrollment_Year'] = as.integer(main_df$Enrollment_Year)

main_df = main_df %>%
  mutate(Seniority = 2022 - Enrollment_Year)

main_df = main_df %>%
  mutate(Total_Offers = AcceptedCmp1 + AcceptedCmp2 + AcceptedCmp3 + AcceptedCmp4 + AcceptedCmp5 )

age_range = main_df %>% 
  select(Age_Range) %>%
  group_by(Age_Range) %>% 
  summarize(num=n()) %>% 
  mutate(percentage=round(num*100/sum(num),2))

ggplot(age_range, aes(x=factor(Age_Range,levels=c('Youth','Middle Aged','Old')),y=num,fill=Age_Range))+ 
  geom_bar(stat='identity') + 
  labs(x='Age Group',y='Count')+
  geom_text(aes(label=paste0(num ,' (',percentage,'%',')')),vjust=-.5)+
  scale_fill_manual(values = c("#41B7C4", "#CCEDB1","#F5CA63" )) +
  theme_bw()

ggplot(data = main_df, aes(x=Total_Spent)) + 
  geom_histogram(bins = 6,aes(y = stat(width*density)),color = "darkblue", fill = "lightblue", 
                 alpha = 0.5) + 
  scale_x_continuous(breaks=seq(0,2500,by=500)) +
  labs(x='Total Spent',y='Probability') +
  scale_y_continuous(labels = scales::percent_format(accuracy=1)) + #from scales
  theme_bw()

ggplot(main_df,aes(x=Total_Spent))+ 
  stat_ecdf(geom='step',size=1,color="#00AFBB",linetype='dashed') +
  scale_y_continuous(breaks=seq(0,1.0,by=0.1))+
  theme_bw()

ggplot(data = main_df, aes(x= Income)) + 
  geom_histogram(bins = 6,aes(y = stat(width*density)),color = "darkblue", fill = "lightblue", alpha = 0.5) + 
  labs(x='Income',y='Probability') +
  scale_x_continuous(limits=c(0,200000),breaks=seq(0,200000,by=20000)) + 
  scale_y_continuous(labels = scales::percent_format(accuracy=1)) +
  theme_bw()

ggplot(main_df,aes(x=Income))+ 
  stat_ecdf(geom='step',size=1,color="#00AFBB",linetype='dashed') +
  scale_x_continuous(limits=c(0,200000),breaks=seq(0,200000,by=20000)) + # Ignoring Outliers
  scale_y_continuous(breaks=seq(0,1.0,by=0.1))+
  theme_bw()

cor.test(main_df$Income, main_df$Total_Spent)

ggplot(main_df,aes(x=Income,y=Total_Spent))+
  geom_point(shape=21, color="black", fill="#69b3a2", size=2)+
  scale_x_continuous(limits=c(0,200000),breaks=seq(0,200000,by=20000)) + # Ignoring Outliers
  geom_smooth(method=lm, se=FALSE, color='darkred',linetype='dashed')+
  theme_bw()

ggplot(main_df, aes(x=Education,y=Total_Spent))+
  geom_boxplot(fill = 2,alpha = 0.5,color = 1,outlier.colour = 2)+
  theme_bw()

ggplot(main_df, aes(x=Marital_Status,y=Total_Spent))+
  geom_boxplot(fill = 2,alpha = 0.5,color = 1,outlier.colour = 2)+
  theme_bw()

ggplot(main_df, aes(x=Age_Range,y=Total_Spent))+
  geom_boxplot(fill = 2,alpha = 0.5,color = 1,outlier.colour = 2)+
  theme_bw()

products_df = main_df %>% select(starts_with("Mnt"))
Product_Name = data.frame(Product_Name=rep(c('Wine','Fruit','Meat','Fish','Sweet','Gold'),each=2240))
Total_Spent = data.frame(Total_Spent = unlist(products_df),row.names=NULL)
products_df = data.frame(Product_Name,Total_Spent)
head(products_df,3)

ggplot(products_df, aes(x=Product_Name,y=Total_Spent))+
  geom_boxplot(fill = 2,alpha = 0.5,color = 1,outlier.colour = 2)+
  theme_bw()

ggplot(data = main_df, aes(x= Total_Purchases)) + 
  geom_histogram(bins = 6,aes(y = stat(width*density)),color = "darkblue", fill = "lightblue", 
                 alpha = 0.5) + 
  labs(x='No of Purchases',y='Probability') +
  scale_y_continuous(labels = scales::percent_format(accuracy=1)) + #from scales
  scale_x_continuous(limits=c(0,50),breaks=seq(0,50,by=5)) + # Ignoring Outliers
  theme_bw()

ggplot(main_df,aes(x=Total_Purchases))+ 
  stat_ecdf(geom='step',size=1,color="#00AFBB",linetype='dashed')+
  scale_y_continuous(breaks=seq(0,1.0,by=0.1))+
  theme_bw()

purchase_df = main_df %>% select(starts_with("Num")) %>% select(ends_with('Purchases'))
Purchase_Name = data.frame(Purchase_Name=rep(c('Deal','Web','Catalog','Store'),each=2240))
Total_Purchases = data.frame(Total_Purchases = unlist(purchase_df),row.names=NULL)
purchase_df = data.frame(Purchase_Name,Total_Purchases)
head(purchase_df,3)

ggplot(purchase_df, aes(x=Purchase_Name,y=Total_Purchases))+
  geom_boxplot(fill = 2,alpha = 0.5,color = 1,outlier.colour = 2)+
  theme_bw()

purchase_df %>% 
  group_by(Purchase_Name) %>% 
  summarize(num=sum(Total_Purchases)) %>% 
  mutate(percentage=round(num*100/sum(num),2))

main_df %>% 
  summarize(Average_Web_Visit = mean(NumWebVisitsMonth))

ggplot(data = main_df, aes(x= NumWebVisitsMonth)) + 
  geom_histogram(bins = 6,aes(y = stat(width*density)),color = "darkblue", fill = "lightblue", alpha = 0.5) + 
  labs(x='No of Web Visits',y='Probability') +
  scale_y_continuous(labels = scales::percent_format(accuracy=1)) + #from scales
  scale_x_continuous(limits=c(0,20),breaks=seq(0,20,by=1)) + # Ignoring Outliers
  theme_bw()

ggplot(main_df,aes(x=NumWebVisitsMonth))+ 
  stat_ecdf(geom='step',size=1,color="#00AFBB",linetype='dashed')+
  scale_y_continuous(breaks=seq(0,1.0,by=0.1))+
  scale_x_continuous(limits=c(0,20),breaks=seq(0,20,by=1)) + # Ignoring Outliers
  theme_bw()

seniority = main_df %>% 
  select(Seniority) %>%
  rename(Total_Years = Seniority) %>%
  group_by(Total_Years) %>% 
  summarize(num=n()) %>% 
  mutate(percentage=round(num*100/sum(num),2))

seniority['Total_Years'] = as.factor(seniority$Total_Years)
ggplot(seniority, aes(x=factor(Total_Years,levels=c(8,9,10)),y=num,fill=Total_Years)) + 
  geom_bar(stat='identity') + 
  labs(x='No of Years ',y='Count')+
  geom_text(aes(label=paste0(num ,' (',percentage,'%',')')),vjust=-.5)+
  scale_fill_manual(values = c("#41B7C4", "#CCEDB1","#F5CA63" )) +
  theme_bw()

main_df %>% 
  group_by(Enrollment_Year) %>% 
  summarize(Total_Spent=sum(Total_Spent)) %>% 
  mutate(percentage=round(Total_Spent*100/sum(Total_Spent),2))

cor.test(main_df$Income, main_df$Total_Purchases)

ggplot(main_df,aes(x=Income,y=Total_Purchases))+
  geom_point(shape=21, color="black", fill="#FCA08D", size=2)+
  scale_x_continuous(limits=c(0,200000),breaks=seq(0,200000,by=20000)) + # Ignoring Outliers
  geom_smooth(method=lm, se=FALSE, color='darkblue',linetype='dashed')+
  theme_bw()

offers = main_df %>% 
  select(Total_Offers) %>%
  group_by(Total_Offers) %>% 
  summarize(num=n()) %>% 
  mutate(percentage=round(num*100/sum(num),2))

offers['Total_Offers'] = as.factor(offers$Total_Offers)
ggplot(offers, aes(x=factor(Total_Offers,levels=c(0,1,2,3,4)),y=num,fill=Total_Offers)) + 
  geom_bar(stat='identity') + 
  labs(x='Accepted No of Offers ',y='Count')+
  geom_text(aes(label=paste0(num ,' (',percentage,'%',')')),vjust=-.5)+
  scale_fill_manual(values = c('#146C36','#F4D166','#2E5A87','#C43241','#4993C0' )) +
  theme_bw()

cmp_df = main_df %>% select('AcceptedCmp1','AcceptedCmp2','AcceptedCmp3','AcceptedCmp4','AcceptedCmp5')
Campaign = data.frame(Campaign = rep(c('Campaign 1','Campaign 2','Campaign 3','Campaign 4','Campaign 5'),each=2240))
No_Of_Offers = data.frame(No_Of_Offers = unlist(cmp_df),row.names=NULL)
cmp_df = data.frame(Campaign, No_Of_Offers)
head(cmp_df,3)

cmp_df = cmp_df %>% filter(No_Of_Offers == 1) %>% 
  group_by(Campaign) %>% 
  summarize(num=n()) %>% 
  mutate(percentage=round(num*100/sum(num),2))

ggplot(cmp_df, aes(x=factor(Campaign),y=num,fill=Campaign)) + 
  geom_bar(stat='identity') + 
  labs(x='Campaign ',y='Count')+
  geom_text(aes(label=paste0(num ,' (',percentage,'%',')')),vjust=-.5)+
  scale_fill_manual(values = c('#146C36','#F4D166','#2E5A87','#C43241','#4993C0' )) +
  theme_bw()

main_df %>% 
  group_by(Total_Offers) %>% 
  summarize(avg_spend = median(Income))

single = main_df %>% filter(Marital_Status == 'Single') %>% group_by(Education) %>% 
  summarize(single = mean(Total_Spent))
in_relationship = main_df %>% filter(Marital_Status == 'In Relationship') %>% group_by(Education) %>% 
  summarize(in_relationship = mean(Total_Spent))

joined_df1 = data.frame(single, in_relationship)
rownames(joined_df1) = c('Basic','Graduation','Master','PhD')
joined_df1 = joined_df1 %>% select(single, in_relationship)
joined_df1

chisq.test(joined_df1)

sqrt(26.893/2240)

single = main_df %>% filter(Marital_Status == 'Single') %>% group_by(Age_Range) %>% 
  summarize(single = mean(Total_Spent)) 
in_relationship = main_df %>% filter(Marital_Status == 'In Relationship') %>% group_by(Age_Range) %>% 
  summarize(in_relationship = mean(Total_Spent))

joined_df2 = data.frame(single, in_relationship)
rownames(joined_df2) = c('Middle Aged','Old','Youth')
joined_df2 = joined_df2 %>% select(single, in_relationship)
joined_df2

chisq.test(joined_df2)

sqrt(42.439/2240)

leveneTest(Total_Spent ~ Education, data = main_df)

oneway.test(Total_Spent ~ Education, data=main_df,var.equal = FALSE)

games_howell_test(Total_Spent ~ Education,data=main_df,conf.level = 0.95)

leveneTest(Total_Spent ~ Marital_Status, data = main_df)

t.test(Total_Spent ~ Marital_Status, data = main_df, var.equal=T)

leveneTest(Total_Spent ~ Age_Range, data = main_df)

model <- aov(Total_Spent ~ Age_Range, data = main_df)
summary(model)

TukeyHSD(model, conf.level=.95)

products_df = products_df %>%
  mutate(Customer_Id = rep(1:2240, times= 6))
#products_df['Product_Name'] = as.factor(products_df$Product_Name)
head(products_df)

model = anova_test(data = products_df, dv = Total_Spent, wid = Customer_Id, within = Product_Name)
model

friedman.test(y=products_df$Total_Spent, groups= products_df$Product_Name, blocks=products_df$Customer_Id)

pairwise.wilcox.test(products_df$Total_Spent,products_df$Product_Name, p.adj = 'bonf')


