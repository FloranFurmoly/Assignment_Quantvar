dfFloran = read.csv("C:\\Users\\UOD Student\\Desktop\\Assignment_itc255\\Floran_Furmoly_itc255.csv")
View(dfFloran)

summary(dfFloran$Purchases_Per_Month)
head(dfFloran)

catPurchases = c()

for (k in 1:length(dfFloran$Purchases_Per_Month)) {
  if(dfFloran$Purchases_Per_Month[k] < 3){
    catPurchases[k] = "ALow"
  } else if (dfFloran$Purchases_Per_Month[k] >=3 & dfFloran$Purchases_Per_Month[k] < 7) {
    catPurchases[k] = "BMedium"
  } else {
    catPurchases[k] = "CHigh"
  }
}

head(catPurchases)
head(dfFloran$Purchases_Per_Month)

FDTQUANT=function(x){
  ABSFreq=table(x)
  RELFreq=round(prop.table(ABSFreq),2)
  CUMFreq=cumsum(RELFreq)
  FDTx=cbind(ABSFreq, RELFreq, CUMFreq)
  return(FDTx)
}

FDTQUANT(catPurchases)


hist(dfFloran$Purchases_Per_Month,
     col='pink',
     main="Purchases per Month")

plot(density(dfFloran$Purchases_Per_Month),
     col='#0033FF',
     main="Density of Purchases")


