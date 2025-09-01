###boxplot
setwd("/Users/yangjianxia/Desktop/npj.data.code/Figs21b.21c")
library(vegan)
library(pheatmap)
library(colorRamps)
library(ggplot2)
data <- read.csv("Cobalamin.biosynthesis.csv",header = T,row.names = 1)
group <- read.csv("group.csv",header = T,row.names = 1)
data1<-data.frame(t(data[,-c(1)]))
sum(rownames(group) != rownames(data1)) 
#data2<-data.frame(data1,group$Phylum)
R<-specnumber(data1)
Shannon<-diversity(data1)
Pielou_evenness<-Shannon/log(R)
KOalpha=cbind(R,Shannon, Pielou_evenness)
data3<-data.frame(KOalpha,stringsAsFactors = F)
data4<-cbind(data3,group)
data4$Phylum<-factor(data4$Phylum,levels=c("Acidobacteriota","Patescibacteria","Proteobacteria",
                                           "Actinobacteriota","Chloroflexota","Bacteroidota",
                                           "Gemmatimonadota","Planctomycetota","Verrucomicrobiota",
                                           "Armatimonadota","Cyanobacteria","Eremiobacterota"))
data4$Phylum<-factor(data4$Phylum,labels=c("Acidobacteriota","Patescibacteria","Proteobacteria",
                                           "Actinobacteriota","Others","Others",
                                           "Others","Others","Others",
                                           "Others","Others","Others"))

col11<-c("red","blue","slateblue1","springgreen","peru")
#write.csv(data4,"Acofactors.vitamins.csv")

h<-ggplot(data=data4, aes(x= Phylum , y= R,color=Phylum))+  
  geom_boxplot( width = 0.5, size=1.5,position = position_dodge(width = 0.5)) +
  scale_colour_manual(values=col11)+
  ylim(0,30)+
  theme_bw()+guides(color=guide_legend(title= "Phylum"))+
  labs(x="",y = "The number of vitamin B12 synthesis genes")+
  theme(text=element_text(size=35,  family="sans"))+
  theme(legend.title = element_text( colour="black",size=35,face = "bold"),
        legend.text = element_text( colour="black",size=35,face = "bold"),
        axis.text.y =element_text(colour="black",size=30),
        axis.title.y=element_text(colour="black",size=35,face = "bold"),
        axis.text.x=element_text(colour="black",size=35,angle = 30,hjust = 1,face = "bold"))
h
g<-h+theme(panel.border = element_rect(fill = NA,color = "black",size=3.5,linetype = "solid"))
p1<-g+theme(legend.position = "none")
p1
ggsave("fig21c.Cobalamin.biosynthesis.pdf",width = 18.27,height = 18.71)
#ggsave("Cobalamin.biosynthesis.png",width = 18.27,height = 18.71)
library(vegan)
library(PMCMRplus)
library(nlme)
library(agricolae)
kruskal_rlt <- function(y, trt) {
  kru_rlt <- kruskal(y, trt, p.adj = "bonferroni")
  kru_lab <- data.frame(
    grp = rownames(kru_rlt$groups),
    sig_lab = kru_rlt$groups$groups
  )
  return(kru_lab)
} 
kruskal.test(data4$R ~ data4$Phylum)
kruskal_rlt(data4$R,data4$Phylum)
mode2<-aov(R ~ Phylum,data=data4)

