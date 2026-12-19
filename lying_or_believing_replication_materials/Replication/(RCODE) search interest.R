##############################################################################################################
##############################################################################################################
###################### RCODE for Reproducing the Figure on Search Interest (Figure 1) ########################
##############################################################################################################
##############################################################################################################

# By: Junyan Jiang
# This Version: November 20, 2015

###############################################################################
################################### Preamble ##################################
###############################################################################

library(foreign)
library(ggplot2)
require(grid)
require(gridExtra)
require(scales)
library(Cairo)
library(reshape2)
library(plyr)
require(coefplot)
library(TeachingDemos)

setwd("C:/Users/Junyan Jiang/Desktop/Replication")

#parameters for ggplot themes
theme_set(theme_bw() + theme(text=element_text(family="Times")))

windowsFonts(Times=windowsFont("TT Times New Roman"))

Sys.setlocale(,"USA")

 
listdele<-function(x){
  a<-x[complete.cases(x),]
  return(a)
}
vplayout <- function(x, y) viewport(layout.pos.row = x, layout.pos.col = y)

###############################################################################
######################## Search Interest Over Time ############################
###############################################################################

d.t<-read.csv("CLY media attention.csv")

d.t$startdate<-substr(d.t$Date,1, 10)
d.t$startdate<-as.Date(d.t$startdate,format='%Y-%m-%d')
dur<-nrow(d.t)
ncol(d.t)
d.t<-d.t[,-c(1,5)]
d.t.melt<-melt(d.t, id="startdate")

d.t.melt$scaler<-c(rep(1,dur),rep(0.8,dur*2))
d.t.melt$alpha<-c(rep(1,dur),rep(0.8,dur*2))


start<-as.Date(c("2006-09-05"),format='%Y-%m-%d')
end<-as.Date(c("2006-11-29"),format='%Y-%m-%d')
svname<-c("CGSS2006")
svy<-data.frame(svname, start, end)

svy$middate<-(end-start)/2+start

d.t.melt$variable<-factor(d.t.melt$variable,labels=c("Chen Liangyu","Shanghai Gang","Corruption"))
chenevent<-as.numeric(as.Date("2006-09-25",format='%Y-%m-%d'))
cols<-c("Chen Liangyu"="red","Shanghai Gang"="blue","Corruption"="orange" )



g.svytime<-ggplot()+geom_rect(aes(xmin=start, xmax=end, ymin=0, ymax=Inf,fill="grey60"), alpha=0.5,data=svy)+
  geom_line(aes(y=value, x=startdate, color=variable,linetype=variable,size=scaler, alpha=alpha),data=d.t.melt)+
  scale_size(range=c(1,1.5))+scale_alpha(range=c(0.7,1))+geom_vline(xintercept=chenevent, col="black", linetype="dashed")+
  theme_bw()+theme(legend.direction="vertical",legend.position=c(0.85,0.65),legend.background=element_rect(fill="transparent"),legend.text=element_text(size=15),legend.box.just="left", legend.title=element_text(size=12), axis.text.x=element_text(size=10, vjust=-0.3),title=element_text(vjust=1))+xlab("")+ggtitle("Timing")+
  ylab("Google Search Interest")+labs(fill="Duration",color="Key terms",linetype="Key terms")+
  guides(size=F, alpha=F,color=guide_legend(order=2),fill=guide_legend(order=1),linetype=guide_legend(order=2))+
  scale_fill_manual(labels="CGSS2006",values="grey60")+
  scale_color_manual(values=cols)



CairoPNG(file="svytime.png",height=2000,width=4000,res=350)
g.svytime
dev.off()
 
#########################################################################
###############      Regional Distribution of Interests    ##############
#########################################################################

d.r<-read.csv("chen region interest.csv")
d.r$pv<-as.character(d.r$pid)
d.r<-d.r[-which(d.r$interest==0),]
d.r$sh<-d.r$pv=="Shanghai"
g.region<-ggplot(aes(x=reorder(pv,-interest),y=interest),data=d.r)+geom_segment(aes(y=0,x=reorder(pv,-interest),xend=reorder(pv,-interest),yend=interest))+geom_point(size=5,shape=21,aes(fill=sh))+theme_bw()+theme(axis.text.x=element_text(angle=90,size=15),title=element_text(vjust=1))+xlab("")+ylab("Regional Search Interests")+ggtitle("Regional Search Interest for Keyword \"Chen Liangyu\":\nSeptember~November 2006")+scale_fill_manual("",values=c("white","black"))+guides(fill=FALSE)



CairoPNG(file="regioninterest.png",height=2000,width=4000,res=350)
g.region
dev.off()
