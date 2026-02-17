                           #Εργασία στην R
                          #Πέτρος Τζαβέλλας
                             #30/10/2024



getwd()
#setwd(" ") set your directory
#-----------------------------------------------------------------------------------------------------------------------
#Part I

data=read.csv("data_exercise.csv")
set.seed(123)

#A

k=sample(100:180,1)
set.seed(123)

data_sample=data[sample(nrow(data),k),]

data_sample$log_eGFR=log(data_sample$eGFR)

data_sample$Gender=factor(data_sample$Gender)
data_sample$Race=factor(data_sample$Race)




iqr=c(IQR_Age=IQR(data_sample$Age),
IQR_Serum=IQR(data_sample$Serum_Creatinine),
IQR_eGFR=IQR(data_sample$eGFR),
IQR_LogeGFR=IQR(data_sample$log_eGFR))
sd1=c(sd_Age=sd(data_sample$Age),
      sd_Serum=sd(data_sample$Serum_Creatinine),
      sd_eGFR=sd(data_sample$eGFR),
      sd_LogeGFR=sd(data_sample$log_eGFR))
cat(paste0(round(prop.table(table(data_sample$Gender)),3)*100,"%"),"|",table(data_sample$Gender),"\n")
cat(paste0(round(prop.table(table(data_sample$Race)),3)*100,"%"),"|", table(data_sample$Race),"\n")      
print(summary(data_sample[,-2:-3]))
print(sd1)
print(iqr)

#B

for (i in 1:nrow(data_sample)){
  if (data_sample$Serum_Creatinine[i]<=0.8){
    data_sample$cat_SC[i]=1
  }
  else if (data_sample$Serum_Creatinine[i]<1){
    data_sample$cat_SC[i]=2
  }
  else {
    data_sample$cat_SC[i]=3
  }
}
data_sample$cat_SC=factor(data_sample$cat_SC,levels = c(1,2,3),labels = c("low","normal","high"))

#C1

hist(data_sample$log_eGFR,xlab = "Log(eGFR)",main = "Histogram of LogeFG",col = "cadetblue3")

#C2

boxplot(data_sample$log_eGFR~data_sample$cat_SC,col=c("snow1","yellowgreen","tomato2"),xlab = "Levels of Creatinine",ylab = "Log(eGFR)",main="Boxplot of Log(eGFR)")

#c3

par(mar = c(4, 4, 4, 4), oma = c(0, 0, 2, 2), bg = "lightgrey", xpd = TRUE)
plot(log_eGFR~Serum_Creatinine,data = data_sample,xlab="Serum Creatnine",ylab = "Log(eGFR)",main="Scatterplot","n")
points(log_eGFR~Serum_Creatinine,data = data_sample[data_sample$Gender=="female",],col="thistle4",cex = 1.3,pch=19)
points(log_eGFR~Serum_Creatinine,data = data_sample[data_sample$Gender=="male",],col="cornflowerblue",cex = 1.3,pch=18)
#legend(x="topright",inset=c(-0.1,0),c("Female","Male"),col = c("thistle4","cornflowerblue"),pch =c(19,18),cex = 1.3)
legend(x="bottomright",c("Female","Male"),col = c("thistle4","cornflowerblue"),pch =c(19,18),cex = 1.3)
#dev.off()

#-----------------------------------------------------------------------------------------------------------------------
#Part II

#A
count_down=function(n){
  x=n:0
  return(x)
}

count_down(100)

#B

count_appearances1=function(x,element){
  k=0
  for (i in 1:length(x)){
    if (x[i]==element){
      k=k+1
    }
  }
  return(k)
}
c= c(1, 1, 1,1, 2, 2, 3)
x=1
count_appearances1(c,x)

#C

count_appearances2=function(x,elements){
  
  k=rep(0, times=length(elements))
  
  for (i in 1:length(elements)) {
    for (j in 1:length(x)) {
      if(elements[i]==x[j]){
        k[i]=k[i]+1
      }
      
    }
    
  }  
  
  return(k)
}


x = c(1, 1, 1, 1, 2, 2, 3)
elements = c(1, 2, 3, 4)
count_appearances2(x,elements)

#D

roll_dices=function(k){
  if ((k>12 | k<2) | (k%%1!=0) ){
    stop("Μη εφικτό αποτέλεσμα")
  }
  i=0
  j=0
  while(j!=k){
    v=sample(1:6,2,TRUE)
    j=sum(v)
    #cat(v,j,"\n")
    i=i+1
  }
  return(i)
}
roll_dices(5.5)


#E


moving_average=function(x,k){
  k=abs(k)
  if ((k%%1!=0)){
    stop("ο αριθμός που δώθηκε δεν είναι φυσικός αριθμός")
  }
  if (!is.numeric(x)){
    stop("το διάνυσμα δεν περιέχει μόνο αριθμούς")
  }
  s=0
  v=rep("NA",times=length(x))
  
  for (i in 1:length(x)){
    if(i-k>0 & i+k<=length(x)){
      for (j in (i-k):(i+k)) {
        s=s+x[j]
      }
      
      s=s/(2*k+1)
      v[i]=s
      s=0
    }
  }
  return(v)
}
x=c(1,4,1,4,10,6,9)
k=2
moving_average(x,k)

















