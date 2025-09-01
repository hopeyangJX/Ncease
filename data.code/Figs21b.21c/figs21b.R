rm(list=ls())
setwd("/Users/yangjianxia/Desktop/npj.data.code/Figs21b.21c")
library(pheatmap)
data <- read.csv("Cobalamin.biosynthesis.csv",header = T,row.names = 1)
data$functions
group <- read.csv("group.csv",header = T,row.names = 1)
ann_colors = list(Phylum=c(Acidobacteriota="red",Patescibacteria="blue",Proteobacteria="slateblue1",
                           Actinobacteriota="springgreen",Chloroflexota="steelblue1",Bacteroidota="tan1",
                           Gemmatimonadota="tomato",Planctomycetota="turquoise",Verrucomicrobiota="violet",
                           Armatimonadota="darkorange",Cyanobacteria="firebrick",Eremiobacterota="darkgreen"),
                  KO=c(K00595="pink",K00768="plum2",
                       K00798="purple",K02188="wheat",
                       K02189="cornsilk3",K02224="cornsilk",
                       K02225="coral4",K02226="coral",
                       K02227="darksalmon",
                       K02228="chocolate4",K02229="chartreuse4",
                       K02230="black",
                       K02231="chartreuse4",K02232="chartreuse",
                       K02233="burlywood4",
                       K02302="#ff00ff",
                       K02303="#ffff00",
                       K02304="#ff9911",
                       K03394="burlywood",
                       K03399="brown4",K03795="bisque4",
                       K05895="bisque",K05934="azure4",
                       K05936="azure",
                       K06042="aquamarine4",K09882="aquamarine",
                       K09883="antiquewhite4",
                       K13540="antiquewhite",K13541="aliceblue",
                       K13542="#0000ee",
                       K19221="dodgerblue4",K21479="deepskyblue4",
                       K22316="deepskyblue"))
data1 <- data[,-1]
group_data <- data.frame(data[,c(1)])
row.names(group_data)=row.names(data)
colnames(group_data) <- c("KO")

#mycolors <- colorRampPalette(c("blue","gray99", "deeppink" , "black"))(40)

pheatmap(data1, annotation_row = group_data,
         annotation_col = group,show_rownames=F,
         cluster_cols=F,cluster_rows=F,
         annotation_colors = ann_colors,cutree_rows=1,
         border=FALSE,
         color = colorRampPalette(c("white","deeppink"))(200),
         filename = "figs21b.pdf",
         cellheight =40.41, cellwidth = 10.32)
#pdf('Cobalamin biosynthesis.pdf', height =40.41, width = 50.32,pointsize = 1)
#dev.off()
