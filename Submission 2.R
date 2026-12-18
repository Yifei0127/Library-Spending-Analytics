# 1. Load data
source("Submission 1.R")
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
print(score(fit(train[ok,],test),test$y))
chart("errors")
plot(p[[best]]/1000,gap/1000,pch=16,col="#176D7690",xlab="Expected spending (USD thousands)",ylab="Actual minus expected (USD thousands)")
abline(h=0,lty=2)
dev.off()
capture.output(sessionInfo(),file="Results/session.txt")

