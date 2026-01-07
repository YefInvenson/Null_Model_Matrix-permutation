rm(list = ls())
#====package====
library(readxl)
library(ggplot2)
library(fitnic)
library(writexl)
library(dplyr)
library(vegan)
library(purrr)
library(broom)#简化包
library(car)#检查方差齐性
library(ggtext)
#====read====
plot22<-read_excel("C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/plot22.xlsx")
plot23<-read_excel("C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/plot23.xlsx")
plot24<-read_excel("C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/plot24.xlsx")
#====function====
#
f_ANPP<-function(data){
  sfm<-data.frame()
  ANPP<-data.frame()
  l=0
  d1<-data.frame()
  d2<-data.frame()
  d3<-data.frame()
  
  for(i in 1:6){
    d1=f_sel2(1,i,data)
    for(j in 1:3){
      d2=f_sel2(4,j-1,d1)
      
      for(k in 1:6){
        if(k==1){
          d3=f_sel2(3,0,d2)
          
          l=l+1
          #===地块
          sfm[l,1]=d3[1,1]
          sfm[l,2:3]=d3[1,3:4]
          
          ANPP[l,1:3]=sfm[l,1:3]
          ANPP[l,4]=sum(d3[,8])
          ANPP[l,5]=ANPP[l,4]*j
        }else{
          d3=f_sel2(3,k-1,d2)
          #d3=f_sel2(3,5*2^(k-2),d2)
          
          l=l+1
          #===地块
          sfm[l,1]=d3[1,1]
          sfm[l,2:3]=d3[1,3:4]
          ANPP[l,1:3]=sfm[l,1:3]
          ANPP[l,4]=sum(d3[,8])
          ANPP[l,5]=ANPP[l,4]*j
        }
      }
    }
  }
  
  colnames(ANPP)<-c("repeat","fer","mow","Biomass","ANPP")
  return(ANPP)
}
#多样性计算函数
f_diversity<-function(data){
  sfm<-data.frame()
  p_simpson<-data.frame()
  p_shannon<-data.frame()
  p_pielou<-data.frame()
  p_berger<-data.frame()
  p_marglef<-data.frame()
  l=0
  d1<-data.frame()
  d2<-data.frame()
  d3<-data.frame()
  
  for(i in 1:6){
    d1=f_sel2(1,i,data)
    for(j in 1:3){
      d2=f_sel2(4,j-1,d1)
     
      for(k in 1:6){
        if(k==1){
          d3=f_sel2(3,0,d2)
          
          l=l+1
          #===地块
          sfm[l,1]=d3[1,1]
          sfm[l,2:3]=d3[1,3:4]
          #===多样性指数
          p_simpson[l,1:3]=sfm[l,1:3]
          p_simpson[l,4]=1-sum(d3[,19])
          
          p_shannon[l,1:3]=sfm[l,1:3]
          p_shannon[l,4]=-sum(d3[,20])
          
          p_pielou[l,1:3]=sfm[l,1:3]
          p_pielou[l,4]=p_shannon[l,4]/log(dim(d3)[1])
          
          p_berger[l,1:3]=sfm[l,1:3]
          p_berger[l,4]=max(d3[,7])/sum(d3[,7])
          
          p_marglef[l,1:3]=sfm[l,1:3]
          p_marglef[l,4]=(dim(d3)[1]-1)/log(d3[1,11])
          
        }else{
          d3=f_sel2(3,k-1,d2)
          #d3=f_sel2(3,5*2^(k-2),d2)
          
          l=l+1
          #===地块
          sfm[l,1]=d3[1,1]
          sfm[l,2:3]=d3[1,3:4]
          #===多样性指数
          p_simpson[l,1:3]=sfm[l,1:3]
          p_simpson[l,4]=1-sum(d3[,19])
          
          p_shannon[l,1:3]=sfm[l,1:3]
          p_shannon[l,4]=-sum(d3[,20])
          
          p_pielou[l,1:3]=sfm[l,1:3]
          p_pielou[l,4]=p_shannon[l,4]/log(dim(d3)[1])
          
          p_berger[l,1:3]=sfm[l,1:3]
          p_berger[l,4]=max(d3[,7])/sum(d3[,7])
          
          p_marglef[l,1:3]=sfm[l,1:3]
          p_marglef[l,4]=(dim(d3)[1]-1)/log(d3[1,11])
          
          
          
        }
      }
    }
  }
  p_simpson[,5]=p_shannon[,4]
  p_simpson[,6]=p_pielou[,4]
  p_simpson[,7]=p_berger[,4]
  p_simpson[,8]=p_marglef[,4]
  colnames(p_simpson)<-c("repeat","fer","mow","Simpson","Shannon","Pielous","Berger","Marglef")
  return(p_simpson)
}
#分组均值函数
f_meansd<-function(n1,n2,n,df){
  mean0<- aggregate(df[,n], by=list(df[,n2], df[,n1]), FUN=mean)
  sd<-aggregate(df[,n], by=list(df[,n2], df[,n1]), FUN=sd)
  len <- aggregate(df[,n], by=list(df[,n2], df[,n1]), FUN=length)
  dff <- data.frame(mean0, sd=sd$x, len=len$x)
  str(dff)
  dd<-f_tukey2(n1,n2,n,df)
  colnames(dff) = c("fer", "mow", "mean", "Sd", "Count")
  dff$Se <- dff$Sd/sqrt(dff$Count) ### 计算标准差
  dff$sig1<-dd$sig_mark1
  dff$sig2<-dd$sig_mark2
  return(dff)
}
#样地编号组合函数
f_numplot<-function(n1,n2,n3,data){
  d<-data.frame()
  for(i in 1:dim(data)[1]){
    
    d[i,1]=data[i,2]
    d[i,2]=paste(data[i,n1],data[i,n2],data[i,n3],sep="-")
  }
  return(d)
}
#样方-物种矩阵生成函数
f_matrix<-function(col_species,col_plots,data){
  a=col_species
  b=col_plots
  
  aa=f_seq(a,data)
  bb=f_seq(b,data)
  
  aaa=data.frame(aa[,a])
  bbb=data.frame(bb[,b])
  
  
  a4=data.frame(aaa[1,1])
  b4=data.frame(bbb[1,1])
  j=1
  k=1
  
  for(i in 1:dim(aaa)[1]){
    if(a4[k,1]!=aaa[i,1]){
      k=k+1
      a4[k,1]=aaa[i,1]
    }
    if(b4[j,1]!=bbb[i,1]){
      j=j+1
      b4[j,1]=bbb[i,1]
    }
  }
  d_a=dim(a4)[1]
  d_b=dim(b4)[1]
  ematrix<-matrix(0,nrow = d_b, ncol = d_a, dimnames = list(t(b4), t(a4)))
  
  for(i in 1:dim(data)[1]){
    for(j in 1:d_a){
      if(data[i,a]==a4[j,1]){
        for(k in 1:d_b){
          if(data[i,b]==b4[k,1]){
            ematrix[k,j]=1
            break
          }
        }
        break
      }
    }
  }
  return(ematrix)
}
#样方矩阵剔除0值函数
f_matfil<-function(data){
  col_sum<-as.data.frame(colSums(data))
  c<-colnames(data)[1]
  d<-data.frame(data[,1])
  for(i in 2:dim(data)[2]){
    if(col_sum[i,1]!=0){
      
      c<-cbind(c,colnames(data)[i])
      d<-cbind(d,data[,i])
    }
  }
  colnames(d)<-c
  return(d)
}
#物种对共同出现频次的统计矩阵函数
f_Cc<-function(n,data){
  num=dim(data)[1]/n
  a=list()
  for(i in 1:num){
    j=i*n-n+1
    b<-data[j:(j+n-1),1:dim(data)[2]]
    
    c<-data.frame(b)
    
    d<-f_matfil(b)
    
    d<-as.matrix(d)
    
    a[[i]]=t(d)%*%d
    
  }
  return(a)
}
#共存指数C-score计算函数
f_Cscore<-function(data){
  C_s<-data.frame()
  for(i in 1:length(data)){
    a=dim(data[[i]])[1]
    vec1<-matrix(1,nrow=1,ncol=a)
    r<-diag(data[[i]])
    CC=(r%*%vec1-data[[i]])*(t(vec1)%*%r-data[[i]])
    CCC=sum(CC[upper.tri(CC)]) / choose(nrow(data[[i]]), 2)
    if(i ==1){
      C_s=as.data.frame(CCC)
    }
    C_s[i]=as.data.frame(CCC)
  }
  return(C_s)
}
#计算p_value和SES
f_pvalue<-function(data,a,nn,re_n){
  
  b<-f_Cc(re_n,data)
  bb<-f_Cscore(b)
  #p value
  cc<-data.frame(matrix(0, nrow = 1, ncol = dim(bb)[2]))
  for(i in 1:nn ){
    c=a[[i]]
    for(j in 1:dim(c)[2]){
      if(c[j]<=bb[j]){
        cc[j]=cc[j]+1
      }
    }
  }
  p_value=cc/(nn+1)
  return(p_value)
}
f_ses<-function(data,a,nn,re_n){
  
  aa<- do.call(rbind, a) 
  mean_v <- colMeans(aa)
  sd_v<-apply(aa, 2, sd)
  
  b<-f_Cc(re_n,data)
  bb<-f_Cscore(b)
  
  #ses value
  ses=(bb-mean_v)/sd_v
  return(ses)
}
#基于样地-物种矩阵，EE假设下，随机化矩阵的C-score指数运算
f_ranC<-function(data,nn,re_n){
  a=list()
  n=dim(data)[1]
  m=dim(data)[2]
  p=sum(data)/(n*m)
  for(i in 1:nn){
    random_matrix<-matrix(rbinom(n*m, size = 1, prob = p), nrow = n, ncol = m)
    r_C_matrix=f_Cc(re_n,random_matrix)
    r_Cscore=f_Cscore(r_C_matrix)
    a[[i]]=r_Cscore
  }
  
  p_value<-f_pvalue(data,a,nn,re_n)
  ses<-f_ses(data,a,nn,re_n)
  
  results<-list()
  results[[1]]<-"p value"
  results[[2]]<-p_value
  results[[3]]<-"ses"
  results[[4]]<-ses
  return(results)
}
#基于样地-物种矩阵，FF 假设下，随机化矩阵的C-score指数运算
f_ranC_F<-function(data,nn,re_n,mm){
  #随机数种子
  set.seed(123)
  #随机抽样，每抽样re_n次生成一个新矩阵，生成nn个矩阵
  null_list <- permatswap(data,
                          method   = "swap",   # 或 "quasiswap"
                          fixedmar = "both",   # 行列和都固定
                          mtype    = "prab",   # 存在-缺失
                          times    = 2000+nn*mm)
  a<-null_list[[3]]
  idx  <- seq(2001, length(a), by = mm)   # 1, 100, 199, ...
  aa <- a[idx]
  #对随机矩阵进行运算,得到物种对共同出现频次的统计矩阵函数
  aaa <- pmap(
    list(re_n, aa),       # 参数按位置对齐
    f_Cc                  # 运算函数
  )
  #计算物种对共同出现频次的统计矩阵，得到随机矩阵的共存指数C-score
  a4 <- pmap(
    list(aaa),       # 参数按位置对齐
    f_Cscore                # 运算函数
  )
  
  p_value<-f_pvalue(data,a4,nn,re_n)
  ses<-f_ses(data,a4,nn,re_n)
  results<-list()
  results[[1]]<-"p value"
  results[[2]]<-p_value
  results[[3]]<-"ses"
  results[[4]]<-ses
  return(results)
  
}
#基于样地-物种矩阵，FE 假设下，随机化矩阵的C-score指数运算
f_ranC_FE<-function(data,nn,re_n,mm){
  #随机数种子
  set.seed(123)
  
  
  #随机抽样，每抽样re_n次生成一个新矩阵，生成nn个矩阵
  a<- f_sample(data,2000+nn*mm)
  idx  <- seq(2001, length(a), by = mm)   # 1, 100, 199, ...
  aa <- a[idx]
  #对随机矩阵进行运算,得到物种对共同出现频次的统计矩阵函数
  aaa <- pmap(
    list(re_n, aa),       # 参数按位置对齐
    f_Cc                  # 运算函数
  )
  #计算物种对共同出现频次的统计矩阵，得到随机矩阵的共存指数C-score
  a4 <- pmap(
    list(aaa),       # 参数按位置对齐
    f_Cscore                # 运算函数
  )
  
  p_value<-f_pvalue(data,a4,nn,re_n)
  ses<-f_ses(data,a4,nn,re_n)
  results<-list()
  results[[1]]<-"p value"
  results[[2]]<-p_value
  results[[3]]<-"ses"
  results[[4]]<-ses
  return(results)
  
}

f_sample<-function(data,samplenum){
  n=dim(data)[1]
  m=dim(data)[2]
  set.seed(123)
  #抽采起始行号
  a1<-sample(n,samplenum,replace = TRUE)
  a3<-sample(n,samplenum,replace = TRUE)
  #抽采置换列号
  b1<-sample(m,samplenum,replace=TRUE)
  a2<-a1
  a4<-a1
  b2<-b1
  for(i in 1:samplenum){
    #抽采除a[1]以外的第二个行号
    a2[i]<-sample(setdiff(1:n, a1[i]), 1)
    a4[i]<-sample(setdiff(1:n, a3[i]), 1)
  }
  for(i in 1:samplenum) {
    #抽采除b[1]以外的第二个列号
    b2[i]<-sample(setdiff(1:m, b1[i]), 1)
  }
  
  null_list<-list()
  for(i in 1:samplenum){
    row_1<-data[a1[i],b1[i]]+data[a2[i],b1[i]]
    row_2<-data[a3[i],b2[i]]+data[a4[i],b2[i]]
    
    if(row_1==row_2){
      c<-data[a1[i],b1[i]]
      data[a1[i],b1[i]]<-data[a4[i],b2[i]]
      data[a4[i],b2[i]]<-c
      d<-data[a2[i],b2[i]]
      data[a1[i],b2[i]]<-data[a3[i],b1[i]]
      data[a3[i],b1[i]]<-d
    }
    null_list[[i]]=data
  }
  
  return(null_list)
}
#====calculate====
#计算样地多样性
div_22<-f_diversity(plot22)
div_23<-f_diversity(plot23)
div_24<-f_diversity(plot24)
#计算样地多样性的重复间均值
div22<-f_meansd(2,3,4,div_22)
div23<-f_meansd(2,3,4,div_23)
div24<-f_meansd(2,3,4,div_24)
#提取样地中物种存在状况
nump22=f_numplot(3,4,1,plot22)
nump23=f_numplot(3,4,1,plot23)
nump24=f_numplot(3,4,1,plot24)
#生成样地-物种矩阵
mat22=f_matrix(1,2,nump22)
mat23=f_matrix(1,2,nump23)
mat24=f_matrix(1,2,nump24)

#write_xlsx(data.frame(mat22),path="C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/mat22.xlsx")
#write_xlsx(data.frame(mat23),path="C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/mat23.xlsx")
#write_xlsx(data.frame(mat24),path="C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/mat24.xlsx")

#生成物种对共存矩阵
coe_c22<-f_Cc(6,mat22)
coe_c23<-f_Cc(6,mat23)
coe_c24<-f_Cc(6,mat24)
#生成单物种存在向量
Cscore22<-f_Cscore(coe_c22)
Cscore23<-f_Cscore(coe_c23)
Cscore24<-f_Cscore(coe_c24)
#EE、FF、FE模型模型
c_ran22<-f_ranC(mat22,9999,6)
c_ran22_f<-f_ranC_F(mat22,9999,6,50)
c_ran22_fe<-f_ranC_FE(mat22,9999,6,50)

c_ran23<-f_ranC(mat23,9999,6)
c_ran23_f<-f_ranC_F(mat23,9999,6,50)
c_ran23_fe<-f_ranC_FE(mat23,9999,6,50)

c_ran24<-f_ranC(mat24,9999,6)
c_ran24_f<-f_ranC_F(mat24,9999,6,50)
c_ran24_fe<-f_ranC_FE(mat24,9999,6,50)

C_score_ses<-data.frame()
C_score_p<-data.frame()

C_score_p[1,1:18]=data.frame(c_ran22[[2]])
C_score_ses[1,1:18]=data.frame(c_ran22[[4]])
C_score_p[2,1:18]=data.frame(c_ran23[[2]])
C_score_ses[2,1:18]=data.frame(c_ran23[[4]])
C_score_p[3,1:18]=data.frame(c_ran24[[2]])
C_score_ses[3,1:18]=data.frame(c_ran24[[4]])
C_score_p[4,1:18]=data.frame(c_ran22_f[[2]])
C_score_ses[4,1:18]=data.frame(c_ran22_f[[4]])
C_score_p[5,1:18]=data.frame(c_ran23_f[[2]])
C_score_ses[5,1:18]=data.frame(c_ran23_f[[4]])
C_score_p[6,1:18]=data.frame(c_ran24_f[[2]])
C_score_ses[6,1:18]=data.frame(c_ran24_f[[4]])
C_score_p[7,1:18]=data.frame(c_ran22_fe[[2]])
C_score_ses[7,1:18]=data.frame(c_ran22_fe[[4]])
C_score_p[8,1:18]=data.frame(c_ran23_fe[[2]])
C_score_ses[8,1:18]=data.frame(c_ran23_fe[[4]])
C_score_p[9,1:18]=data.frame(c_ran24_fe[[2]])
C_score_ses[9,1:18]=data.frame(c_ran24_fe[[4]])
#整理数据
for(i in 1:3){
  #i plots
  if(i==1){
    data=div_22
  }else if(i==2){
    data=div_23
  }else if(i==3){
    data=div_24
  }
  for(j in 1:6){
    #j repeat
    for(k in 1:3){
      #k mow
      for(l in 1:6){
        #l fer
        num=18*(j-1)+6*(k-1)+l
        data[num,9]=C_score_ses[3*(i-1)+1,6*(k-1)+l]
        data[num,10]=C_score_p[3*(i-1)+1,6*(k-1)+l]
        data[num,11]=C_score_ses[3*(i-1)+2,6*(k-1)+l]
        data[num,12]=C_score_p[3*(i-1)+2,6*(k-1)+l]
        data[num,13]=C_score_ses[3*(i-1)+3,6*(k-1)+l]
        data[num,14]=C_score_p[3*(i-1)+3,6*(k-1)+l]
        
      }
    }
  }
  colnames(data)<-c("repeat","fer","mow","Simpson","Shannon","Pielous","Berger","Marglef","ee_ses","ee_p","ff_ses","ff_p","ef_ses","ef_p")
  if(i==1){
    div_22=data
  }else if(i==2){
    div_23=data
  }else if(i==3){
    div_24=data
  }
}
 # write_xlsx(div_22,path="C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/div_22.xlsx")
 # write_xlsx(div_23,path="C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/div_23.xlsx")
 # write_xlsx(div_24,path="C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/div_24.xlsx")
#====Analysis====
div_22<-read_excel("C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/div_22.xlsx")
div_23<-read_excel("C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/div_23.xlsx")
div_24<-read_excel("C:/Users/Yef0/Desktop/study/data_unprocessed/Fertilizing_and_Mowing/div_24.xlsx")
df=div_22
#正态性分布检验
shapiro.test(df$Shannon)
shapiro.test(df$Pielous)
shapiro.test(df$Berger)
#方差齐次检验
df$fer <- as.factor(df$fer)
df$mow <- as.factor(df$mow)
leveneTest(Biomass ~ fer, data = df)  # 仅测试 fer 的分组
leveneTest(Biomass ~ mow, data = df)  # 仅测试 mow 的分组
leveneTest(ANPP ~ fer, data = df)  # 仅测试 fer 的分组
leveneTest(ANPP ~ mow, data = df)  # 仅测试 mow 的分组
#双因素方差分析
model <- aov(Shannon ~ fer * mow, data = df)
summary(model)
#事后检验
T_result<-TukeyHSD(model)
tukey_df <-  tidy(T_result)



#线性拟合模型
model<-lm(df[,15] ~ df[,13], data =df)
summary(model)

#====figure====
ses_p<-read_xlsx("C:/Users/Yef0/Desktop/study/Article2/Pearson相关性系数.xlsx")
ses_p[10,8]="0.07"
df=div_22
df$ff_ses=(div_22$ff_ses+div_24$ff_ses)/2
df$fer <- as.factor(df$fer)
df$mow <- as.factor(df$mow)
data=df
#方块图
data=ses_p[1:9,]
data=ses_p[10:18,]

ggplot(data = data,
       aes(x = null, y = index, fill = effect_size)) +
  geom_tile()+
  geom_text(aes(label = sigg), color = "black", size = 5) +scale_fill_gradient2(
    low  = "orange2",   # 低值
    mid  = "white",  # 中间
    high = "green4",    # 高值
    midpoint = 0,    # 把“白”对准的数值，按需改
    name = "皮尔逊相关系数\nPearson's correlation"
  )+
  labs(x="零模型效应量\nNull Model SES",y="物种多样性指数\nSpecies Diversity Index")+
  theme_bw() +
  coord_fixed(ratio = 1)+
  theme(
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    axis.text.x     = element_text(family = "serif",color='black',size = 16),
    axis.text.y     = element_text(angle = 90, hjust = 1, vjust = 0.5,
                               family = "serif", color = 'black', size = 16),
    axis.title.x    = element_text(family = "serif",color='black',size = 18),   # 横轴
    axis.title.y    = element_text(family = "serif",color='black',size = 18),   # 纵轴
    legend.title    = element_text(family = "serif",color='black',size = 18),   # 图例
    legend.text     = element_text(family = "serif",color='black',size = 16),   # 图例
  )


ggplot(data = data,
       aes(x = null, y = index, fill = effect_size)) +
  geom_tile()+
  geom_text(aes(label = paste(SES,p_sig)), color = "black", size = 5) +
  scale_fill_gradient(low = "green", high = "#A52A2A",name="效应量 (FF零模型)\nSES (FF null-model)") +
  labs(x="刈割频次\nMowing frequency times yr⁻¹",y="氮施肥水平\nNirogen level")+
  theme_bw() +
  coord_fixed(ratio = 1)+
  theme(
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    axis.text       = element_text(family = "serif",color='black',size = 16),
    axis.title.x    = element_text(family = "serif",color='black',size = 18),   # 横轴
    axis.title.y    = element_text(family = "serif",color='black',size = 18),   # 纵轴
    legend.title    = element_text(family = "serif",color='black',size = 18),   # 图例
    legend.text     = element_text(family = "serif",color='black',size = 16),   # 图例
  )
#箱线图
df_p_val1 <- df %>% 
  group_by(fer) %>% 
  wilcox_test(formula = Shannon ~ mow) %>% 
  add_significance(p.col = 'p',cutpoints = c(0,0.001,0.01,0.05,1),symbols = c('***','**','*','ns')) %>% 
  add_xy_position(x='fer')
#组间比较
df_p_val2 <- df %>% 
  wilcox_test(formula = Shannon ~ fer) %>% 
  add_significance(p.col = 'p',cutpoints = c(0,0.001,0.01,0.05,1),symbols = c('***','**','*','ns')) %>% 
  add_xy_position()

ggplot()+
  geom_boxplot(data = df,mapping = aes(x=fer,y=Shannon,fill=mow))+
  geom_point(data = df, 
             mapping = aes(x = fer, y = Shannon, color = mow), 
             position = position_dodge(width = 0.75),
             size = 1,
             stroke = 1) +
  scale_fill_manual(values = c('#B24745FF','#EFC000FF','#0073C2FF'),
                    name="刈割频次\nMowing frequency times yr⁻¹")+
  scale_color_manual(values = c('black','black','black'),
                     name = "刈割频次\nMowing frequency times yr⁻¹") +
  #stat_pvalue_manual(data = df_p_val1,label = '{p.signif}',tip.length = 0,step.increase  = 0,y.position = df_p_val1$y.position*0.8+0.35)+
  #stat_pvalue_manual(data = df_p_val2,label = '{p.signif}',tip.length = 0.01,step.increase  = 0.04,y.position = 2.85)+
  labs(x='氮施肥水平\nNirogen level',y='香农-维纳多样性指数\nShannon-Wiener Diversity Index')+
  theme_test()+
  theme(plot.caption = element_markdown(face = 'bold'),
        axis.title = element_text(family = "serif",color='black', size = 14),
        axis.text = element_text(family = "serif",color='black', size = 12),
        legend.position      = c(0.95, 0.95), # 右上角
        legend.justification = c(1, 1),   # 图例边框的右上角对齐到坐标 (1,1)legend.direction = "horizontal", # 图例内部横向排
        legend.title = element_text( family = "serif",color='black',size = 14),
        legend.text = element_text( family = "serif",color='black',size = 12),
        legend.key.width  = unit(1.2, "cm"),  # 每个色块宽
        legend.key.height = unit(0.8, "cm"))+
  scale_y_continuous(limits = c(1, 4))   # 仅显示 1–6 区间#+   # 每个色块高
#====
bio22<-f_ANPP(plot22)
bio23<-f_ANPP(plot23)
bio24<-f_ANPP(plot24)
div_22<-cbind(div_22,bio22[,4:5])
div_23<-cbind(div_23,bio23[,4:5])
div_24<-cbind(div_24,bio24[,4:5])
#====拟合====
df=div_24
df$fer <- as.factor(df$fer)
df$mow <- as.factor(df$mow)

y <- df$Shannon
x <- df$ff_ses
x0<- df$ef_ses
loess_model <- loess(y ~ x0, span = 0.75)
lm_model<-lm(y ~ x)
lm_summary<-summary(lm_model)
n <- length(y)
p <- loess_model$trace.hat # 模型的有效自由度
# 计算残差平方和
rss_full <- sum(residuals(loess_model)^2)
rss_null <- sum((y - mean(y))^2)
# 计算近似F统计量和p值
f_stat_manual <- ((rss_null - rss_full) / (p - 1)) / (rss_full / (n - p))
p_value_manual <- pf(f_stat_manual, p - 1, n - p, lower.tail = FALSE)
cat("\nLOESS模型结果 (手动计算):\n")
cat(sprintf("近似 F 值: %.4f\n", f_stat_manual))
cat(sprintf("近似 p 值: %.6f\n", p_value_manual))
cat(sprintf("R-squared: %.4f\n", 1 - rss_full/rss_null))
lm_p <- pf(lm_summary$fstatistic[1], lm_summary$fstatistic[2], lm_summary$fstatistic[3], lower.tail = FALSE)

ggplot(df, aes(x = ff_ses, y = Shannon)) +
  geom_point(size=2.5,stroke = 0.5,alpha=0.4) +
  geom_smooth(method = "loess",linewidth=1.2, span = 0.75,color="#B24745FF",level=0.999,fill="#EFC000FF",alpha=0.1)+
  geom_smooth(method = "lm",linewidth=1.2,color="black",level=0.999,fill="#0073C2FF",alpha=0.1)+
              #color = "blue", fill = "lightblue", se = TRUE) +
  labs( x = "效应量 (FF零模型)\nSES (FF null-model)", y = "香农-维纳多样性指数\nShannon-Wiener Diversity Index") +
  theme_test()+
  theme(plot.caption = element_markdown(face = 'bold'),
        axis.title   = element_text(family = "serif",color='black', size = 14),
        axis.text    = element_text(family  = "serif",color='black', size = 14),
        legend.position        = "inside",
        legend.position.inside = c(0.95, 0.95), # 右上角
        legend.justification   = c(1, 1),   # 图例边框的右上角对齐到坐标 (1,1)legend.direction = "horizontal", # 图例内部横向排
        legend.title           = element_text( family = "serif",color='black',size = 14),
        legend.text            = element_text( family = "serif",color='black',size = 12),
        )+
  coord_cartesian(ylim = c(1.0, 4.0))

