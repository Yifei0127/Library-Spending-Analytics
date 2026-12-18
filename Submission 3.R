
dir.create("Final_results", showWarnings = FALSE)
save_table <- function(x, name) write.csv(x, paste0("Final_results/", name, ".csv"), row.names = FALSE)

# 1. Select libraries
d <- read.csv("library_systems_FY2024_raw.csv", colClasses = c(STATSTRU="character"))
stopifnot(!anyDuplicated(d$FSCSKEY))
rules <- with(d, list(
  eligible = C_FSCS=="Y" & STATSTRU=="00",
  outlets = CENTLIB==1 & BRANLIB==0 & BKMOB==0,
  population = POPU_LSA>=5000 & POPU_LSA<=50000,
  spending = F_ELMATX=="R_24" & ELMATEXP>=0,
  inputs = TOTINCM>0 & TOTSTAFF>=0 & OBEREG %in% 1:8))
keep <- rep(TRUE,nrow(d))
counts <- nrow(d)
for (rule in rules) {
  keep <- keep & !is.na(rule) & rule
  counts <- c(counts,sum(keep))
}
diary <- data.frame(step=c("Raw",names(rules)),remaining=counts,removed=c(0,-diff(counts)))
save_table(diary,"diary")
d <- d[keep,]
d$region <- factor(d$OBEREG)
d$income <- d$TOTINCM/1000000
d$people <- d$POPU_LSA/1000
d$y <- d$ELMATEXP
save_table(d,"libraries")

# 2. Summaries
stats <- function(x) c(min(x),quantile(x,.25),median(x),mean(x),quantile(x,.75),max(x))
s <- t(sapply(d[c("y","TOTINCM","TOTSTAFF","POPU_LSA")],stats))
colnames(s) <- c("Min","Q1","Median","Mean","Q3","Max")
save_table(data.frame(variable=rownames(s),s),"summary")
print(diary)
print(s)
print(c(zero=sum(d$y==0),shared=sum(d$y==0 & d$EBOOK_CO=="Y")))
.libPaths(c("R_library",.libPaths()))
if (!requireNamespace("randomForest",quietly=TRUE))
  install.packages("randomForest",repos="https://cloud.r-project.org")
library(randomForest)
set.seed(2410)
id <- sample(nrow(d),floor(.8*nrow(d)))
train <- d[id,]
test <- d[-id,]
fold <- sample(rep(1:5,length.out=nrow(train)))
save_table(data.frame(id=c(train$FSCSKEY,test$FSCSKEY),fold=c(fold,rep(0,nrow(test)))),"split")

# 2. Compare peers
fit <- function(a,b) {
  f <- y ~ income + people + TOTSTAFF + region
  line <- lm(f,a)
  forest <- randomForest(f,a,ntree=400,mtry=2,nodesize=5)
  data.frame(Population=b$people*median(a$y/a$people),
    Income=b$income*median(a$y/a$income),
    Linear=pmax(0,predict(line,b)),
    Forest=predict(forest,b))
}
score <- function(p,y) t(sapply(p,function(x)
  c(MAE=mean(abs(x-y)),RMSE=sqrt(mean((x-y)^2)),MedAE=median(abs(x-y)),
    R2=if (var(y)>0) 1-sum((x-y)^2)/sum((y-mean(y))^2) else NA_real_,Bias=mean(x-y))))
cv <- NULL
for (j in 1:5) {
  b <- train[fold==j,]
  cv <- rbind(cv,data.frame(y=b$y,fit(train[fold!=j,],b)))
}
v <- score(cv[-1],cv$y)
best <- rownames(v)[which.min(v[3:4,1])+2]
print(v)
print(best)

# 3. Test errors
p <- fit(train,test)
m <- score(p,test$y)
print(m)
save_table(data.frame(model=rownames(m),setNames(as.data.frame(v),paste0("CV_",colnames(v))),setNames(as.data.frame(m),paste0("Test_",colnames(m)))),"metrics")
gap <- test$y-p[[best]]
review <- data.frame(test[c("FSCSKEY","LIBNAME","STABR","y","TOTINCM","EBOOK_CO")],p,gap)
save_table(review[order(-abs(gap)),],"review")
print(summary(gap))
print(c(sum(test$y==0),sum(head(sort(abs(gap),decreasing=TRUE),67))/sum(abs(gap))))
for (k in list(test$y==0,test$TOTINCM>median(train$TOTINCM),test$TOTINCM<=median(train$TOTINCM))) {
 print(sum(k))
 print(score(p[k,],test$y[k]))
}
print(median(train$TOTINCM))
print(head(review[order(-abs(gap)),],3))
print(table(sign(gap[order(-abs(gap))[1:67]])))
# 4. Check unusual inputs
ok <- with(train,TOTINCM>1 & F_TOTINC=="R_24" & F_TOTSTF=="R_24")
print(sum(!ok))
# 5. Add resource intensity and distinguish unknown access
features <- function(x) {
  x$perResident <- x$TOTINCM/x$POPU_LSA
  x$staffRate <- x$TOTSTAFF/x$people
  x$logSize <- log(x$people)
  x$scaleIncome <- x$income*x$logSize
  x$access <- factor(x$EBOOK_CO,levels=c("N","Y","M"))
  stopifnot(!anyNA(x$access))
  x
}
train <- features(train)
test <- features(test)
f <- y ~ income + people + TOTSTAFF + region + perResident + staffRate + logSize + scaleIncome + access
# Tune on development folds only. Keep tree count fixed.
grid <- expand.grid(mtry=c(2,4,7),node=c(5,20))
grow <- function(x,i) randomForest(f,x,ntree=400,mtry=grid$mtry[i],nodesize=grid$node[i])
set.seed(6610)
oof <- matrix(NA_real_,nrow(train),nrow(grid)+1)
for(j in 1:5) {
  a <- train[fold!=j,]
  b <- train[fold==j,]
  oof[fold==j,1] <- pmax(0,predict(lm(f,a),b))
  for(i in seq_len(nrow(grid))) oof[fold==j,i+1] <- predict(grow(a,i),b)
}
grid$MAE <- colMeans(abs(oof[,-1]-train$y))
print(grid)
save_table(grid,"tuning")
i <- which.min(grid$MAE)
model <- grow(train,i)
line <- lm(f,train)
print(mean(abs(oof[,1]-train$y)))
print(coef(summary(line)))
save_table(data.frame(term=names(coef(line)),coef(summary(line))),"coefficients")
p$Enhanced <- pmax(0,predict(line,test))
p$Tuned <- predict(model,test)
low <- test$TOTINCM<=median(train$TOTINCM)
p$Hybrid <- ifelse(low,p$Income,p$Tuned)
for(g in list(All=rep(TRUE,nrow(test)),Lower=low,Upper=!low,Zero=test$y==0)) print(score(p[g,],test$y[g]))
for(k in c("Tuned","Hybrid","Enhanced")){
  r <- test$y-p[[k]]
  top <- order(-abs(r))[1:67]
  print(c(k,sum(r[top]>0),sum(abs(r[top]))/sum(abs(r)),sum(low[top]),sum(abs(r)),max(r),min(r)))
}
# 6. Compare two review policies with the same capacity
delta <- test$y-p$Tuned
ranked <- order(-abs(delta))
pooled <- ranked[1:67]
strat <- c(head(ranked[low[ranked]],32),head(ranked[!low[ranked]],35))
coverage <- function(ix) c(lower=sum(low[ix]),positive=sum(delta[ix]>0),
                           share=sum(abs(delta[ix]))/sum(abs(delta)))
policies <- rbind(Pooled=coverage(pooled),Stratified=coverage(strat))
print(policies)
save_table(data.frame(policy=rownames(policies),policies),"policies")
save_table(data.frame(id=test$FSCSKEY,actual=test$y,p,delta,low,
  pooled=seq_along(delta)%in%pooled,stratified=seq_along(delta)%in%strat),"accounts")
groups <- list(All=rep(TRUE,nrow(test)),Lower=low,Upper=!low,Zero=test$y==0)
results <- do.call(rbind,lapply(names(groups),function(label){
  ix <- groups[[label]]
  data.frame(group=label,method=names(p),score(p[ix,],test$y[ix]))
}))
save_table(results,"evaluation")
# Hold the selected settings fixed for the quality check
print(score(data.frame(Strict=predict(grow(train[ok,],i),test)),test$y))
# Preserve the original cohort figures
# 7. Figures
chart <- function(name) {
  png(paste0("Final_results/",name,".png"),1800,780,res=240)
  par(mar=c(5.5,5.3,.5,.6),mgp=c(3.5,.7,0),las=1,bty="l")
}
bands <- cut(d$y,c(-1,0,5000,10000,25000,50000,100000,Inf),
 labels=c("Zero","1 to 5k","5k to 10k","10k to 25k","25k to 50k","50k to 100k","Over 100k"))
chart("spending")
b <- table(bands)
x <- barplot(b,col="#176D76",border=NA,ylim=c(0,max(b)*1.2),ylab="Libraries",cex.names=.78,xlab="Annual electronic spending (USD, k = thousand)")
text(x,b,b,pos=3)
dev.off()
g <- cut(d$TOTINCM,quantile(d$TOTINCM,0:4/4),include.lowest=TRUE,labels=paste("Q",1:4,sep=""))
print(tapply(d$y,g,stats))
print(quantile(d$TOTINCM))
chart("income")
boxplot(d$y/1000~g,outline=FALSE,col="#9ACBC6",ylab="Spending (USD thousands)",xlab="Operating income quartile, lowest to highest")
dev.off()
chart("errors")
plot(p$Tuned/1000,delta/1000,col="#16686799",pch=16,xlab="Tuned estimate (USD thousands)",ylab="Gap (USD thousands)")
abline(h=0,lty=2)
dev.off()
chart("groups")
par(mar=c(5.5,7,1,1))
bars <- sapply(groups[c("Lower","Upper")],function(ix)
  score(p[ix,c("Income","Enhanced","Tuned")],test$y[ix])[,1])
barplot(bars/1000,horiz=TRUE,beside=TRUE,col=c("#899BAF","#BA672E","#126B6B"),
        names.arg=c("Lower","Higher"),xlab="Mean absolute error (USD thousands)",xlim=c(0,31))
legend("bottomright",legend=c("Income rule","Expanded regression","Tuned forest"),
       fill=c("#899BAF","#BA672E","#126B6B"),bty="n",cex=.9)
dev.off()
capture.output(sessionInfo(),file="Final_results/session.txt")


