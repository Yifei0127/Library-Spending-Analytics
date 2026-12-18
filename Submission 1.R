# Run from the project folder
dir.create("Results", showWarnings = FALSE)
save_table <- function(x, name) write.csv(x, paste0("Results/", name, ".csv"), row.names = FALSE)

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
print(table(d$F_TOTINC,d$F_TOTSTF))

# 3. Figures
chart <- function(name) {
  png(paste0("Results/",name,".png"),1800,780,res=240)
  par(mar=c(3.6,4.3,.5,.6),mgp=c(2.4,.7,0),las=1,bty="l")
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
