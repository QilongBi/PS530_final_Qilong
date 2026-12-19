################################ RCODE for Analyzing Experiments in  ########################################
###### LYING OR BELIEVING: MEASURING PREFERENCE FALSIFICATION FROM A POLITICAL PURGE IN CHINA ###############
#############################################################################################################
# By: Junyan Jiang
# November 20, 2015

library(foreign)
library(ggplot2)
require(gridExtra)
require(Cairo)
library(reshape2)
library(plyr)
library(scales)
 
Sys.setlocale(,"CHS")
##################################################################################################################
####################### Figure 2: Evaluating Relative Sensitivity of Explicit and Implicit Measures ##############
##################################################################################################################
setwd("C:/Users/Junyan Jiang/Desktop/Replication")
d<-read.csv("data_exp_sensitivity.csv")
var<-c("comp","demo","resp","sat", "legalcynic","cadrebenefit")
mu.sens<-apply(d[,paste(var,"sens",sep=".")],2, mean)
se<-apply(d[,paste(var,"sens",sep=".")],2, function(x) sqrt(var(x)/length(x)))
labels<-c("Compliance","Development over\n Democracy","Government \n over Law","Happiness","Judicial Independence","Beneficiary Group*")
D.sens<-data.frame(cbind(mu.sens,lb=mu.sens+qnorm(0.05)*se,ub=mu.sens+qnorm(0.95)*se),lab=labels)
D.sens$lab<-factor(D.sens$lab,levels=rev(labels))


g.sens<-ggplot(aes(x=reorder(lab,mu.sens),y=mu.sens),data=D.sens)+geom_pointrange(aes(ymin=lb,ymax=ub),size=1)+coord_flip()+xlab("")+ylab("")+ggtitle("How Sensitive is\nthis Question?")+theme_bw()+theme(text=element_text(family="Times"),axis.text.y=element_text(size=15),title=element_text(vjust=1))

#plot difference in answers
D.ans<-data.frame(matrix(NA,length(var),4))
names(D.ans)<-c("lab","delta","lb","ub")
for(i in 1:length(var)){
  tfit<-t.test(as.formula(eval(parse(text=paste(var[i],"ans",sep=".")))~trt),data=d,conf.level=0.9)
  D.ans[i,1]<-var[i]
  D.ans[i,2]<-tfit$estimate[1]-tfit$estimate[2]
  D.ans[i,3:4]<-tfit$conf.int
}
D.ans$lab<-factor(D.ans$lab,levels=rev(c("comp","demo","resp","legalcynic","cadrebenefit","sat")))
D.ans[D.ans$lab%in%c("legalcynic","cadrebenefit"),2:4]<--D.ans[D.ans$lab%in%c("legalcynic","cadrebenefit"),2:4]
g.ans<-ggplot(aes(x=lab,y=delta),data=D.ans)+geom_pointrange(aes(ymin=lb,ymax=ub),size=1)+geom_hline(yintercept=0)+coord_flip()+xlab("")+ylab("")+ggtitle("\" Most People's Answer\"\n-\"Your Real Answer \"")+theme_bw()+theme(text=element_text(family="Times"),axis.text.y=element_blank(),axis.ticks.y=element_blank(),title=element_text(vjust=1))


cgss<-read.dta("data_cgss06.dta",convert.underscore=T)
cgss<-cgss[which(cgss$.mi.m==0),]
cgss$sh<-as.numeric(cgss$provid==31)

d.m<-cgss[cgss$inbetween==1,c("comp","respgov","demo2","legalcynic","sat","cadrebenefit","sh")]

 
rmiss<-function(x) mean(is.na(x))
dmiss<-ddply(d.m,.(sh),numcolwise(rmiss))

d.miss<-data.frame(t(dmiss))[-1,]
names(d.miss)<-c("nsh","sh")
d.miss$id<-rownames(d.miss)
d.mm<-melt(d.miss,id="id")
d.mm$id<-factor(d.mm$id,level=rev(c("comp","demo2","respgov","legalcynic","cadrebenefit","sat")))

d.mm[c(6,12),"value"]<-NA
pd<-position_dodge(width=.7)
g.miss<-ggplot(aes(x=id,y=value),data=d.mm)+geom_bar(stat="identity",aes(fill=variable),color="black",width=.7,position="dodge")+geom_text(aes(x=id, y=value+0.02, group=variable,label=paste(round(value,3)*100,"%",sep="")),position=pd)+coord_flip()+theme_bw()+theme(text=element_text(family="Times"),axis.ticks.y=element_blank(),axis.text.y=element_blank(),legend.position=c(0.85,0.12),legend.background=element_rect(fill='transparent'),title=element_text(vjust=1))+ggtitle("% Missing Value")+labs(y="",x=NULL)+scale_fill_manual("",breaks=c("sh","nsh"),values=c("white","grey60"),labels=c("Shanghai","Non-Shanghai"))+scale_y_continuous(labels=percent_format(),limits=c(0,0.15))


library(gridExtra)
library(grid)
g1<-ggplot_gtable(ggplot_build(g.sens))
g2<-ggplot_gtable(ggplot_build(g.ans))
g3<-ggplot_gtable(ggplot_build(g.miss))


maxheight<-unit.pmax(g1$heights[2:3],g2$heights[2:3])
g1$heights[2:3]<-maxheight
g2$heights[2:3]<-maxheight
g3$heights[2:3]<-maxheight




CairoPNG(file="expsens.png",height=3200, width=4500,res=450)
grid.newpage() #create a new page
grid.arrange(g1,g2,g3,nrow=1,newpage=F,widths=unit(c(1,0.6,0.6),"null"))
dev.off()

