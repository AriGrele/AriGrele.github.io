library(glue)
library(lubridate)
library(dplyr)
library(tidyr)
library(ggplot2)

frame_sort=function(data,vars,...){
  return(data[do.call(order,c(lapply(vars,\(x)data[,x]),list(...))),])}

study_data = read.csv('./data/example_data.csv')|>
  within({
    time = as.POSIXct(time,format = '%Y:%m:%d %H:%M:%S')
    hour = hour(time)
    yday = yday(time)})
 # merge(read.csv('../data/metadata_tiputini.csv'),by='camera')









summary_stats = summarise(study_data,images = length(unique(paste(path,time))),abnd.s = sum(abnd),abnd.m=round(mean(abnd),2),rich.m=round(mean(rich),2),mass.m=mean(mass.m),mass.s=sum(mass.s),.by=order)
l1 = summary_stats[summary_stats$order=='All insects',][2:5]|>
  format(big.mark=",", trim=T)

l2 = subset(summary_stats,!order%in%c('All insects','unknown'))|>
  transform(abnd = round(abnd.s/sum(abnd.s)*100,2))|>
  frame_sort('abnd',decreasing=T)

l2.5 = c(glue('The {min(nrow(l2),5)} most common orders by abundance were '))

for(i in 1:min(nrow(l2),5)){
  if(i==min(nrow(l2),5)){l2.5=c(l2.5,glue('and {l2$order[i]} ({l2$abnd[i]}% of individuals), '))}
  else{l2.5=c(l2.5,glue('{l2$order[i]} ({l2$abnd[i]}% of individuals), '))}}

if(nrow(l2)>5){
  l2.5=c(l2.5,glue('with an additional {nrow(l2)-5} orders comprising the remaining {sum(l2$abnd[6:nrow(l2)])}% of individuals.'))}

l3 = subset(summary_stats,!order%in%c('All insects','unknown'))|>
  transform(abnd = round(mass.s/sum(mass.s)*100,2),mass.m = mass.m)|>
  frame_sort('mass.m',decreasing=T)

l3.5 = c(glue('The largest insects belonged, on average, to the orders '))

for(i in 1:min(nrow(l3),5)){
  if(i==min(nrow(l3),5)){l3.5=c(l3.5,glue('and {l3$order[i]}. '))}
  else{l3.5=c(l3.5,glue('{l3$order[i]}, '))}}

l3 = l3[order(l3$abnd,decreasing=T),]
l3.5 = c(l3.5,glue('The largest contributers to estimated total biomass were '))

for(i in 1:min(nrow(l3),5)){
  if(i==min(nrow(l3),5)){l3.5=c(l3.5,glue('and {l3$order[i]} ({l3$abnd[i]}% of biomass), '))}
  else{l3.5=c(l3.5,glue('{l3$order[i]} ({l3$abnd[i]}% of biomass), '))}}

if(nrow(l2)>5){
  l3.5=c(l3.5,glue('with an additional {nrow(l3)-5} orders comprising the remaining {sum(l3$abnd[6:nrow(l3)])}% of biomass.'))}


glue('<div class="interior">Across the {l1[1]} images analyzed, a total estimated {l1[2]} insects were observed, with an average of {l1[3]} insects per image and {l1[4]} species per image.</div>')|>
  cat(file='./assets/l1.html')
glue('<div class="interior">{paste(l2.5,collapse="")} {paste(l3.5,collapse="")}</div>')|>
  cat(file='./assets/l2.html')


study_data = study_data[order(study_data$order),]
study_data$order=factor(study_data$order,levels=rev(unique(study_data$order)))

site_theme = theme_classic()+
  theme(text=element_text(size=20),
        axis.text.x = element_text(size=12),
        panel.background = element_rect(color='black'))

cowplot::plot_grid(
  summarise(study_data,abnd=sum(abnd),.by=order)|>
  ggplot(aes(abnd,order))+
    geom_bar(stat='summary')+
    xlab('Abundance')+
    ylab('Arthropod order')+
    site_theme, 
  
  summarise(study_data,mass.m=mean(mass.m),.by=order)|>
    ggplot(aes(mass.m/max(mass.m),order))+
    geom_bar(stat='summary')+
    xlab('Average size')+
    ylab('')+
    scale_y_discrete(breaks=unique(study_data$order),labels=rep('',length(unique(study_data$order))))+
    site_theme, 
  
  summarise(study_data,mass.s=sum(mass.s),.by=order)|>
    ggplot(aes(mass.s/max(mass.s),order))+
    geom_bar(stat='summary')+
    xlab('Total biomass')+
    ylab('')+
    scale_y_discrete(breaks=unique(study_data$order),labels=rep('',length(unique(study_data$order))))+
    site_theme,
  ncol=3,rel_widths = c(1.4,1,1))|>
  ggsave('./assets/ss_orders_figure.png',plot=_,width=10,height=7,scale=1,type='cairo-png');system2('open','./assets/ss_orders_figure.png')





library(tidyr)

pivot_longer(study_data, )
ggplot(study_data,aes(habitat,abnd))+
  geom_point(stat='summary')+
  geom_errorbar(stat='summary')










tip = sttidyrtip = study_data = read.csv('../data/metrics_tiputini.csv')|>
  within({
    time = as.POSIXct(time,format = '%Y:%m:%d %H:%M:%S')
    hour = hour(time)
    yday = yday(time)})|>
  merge(read.csv('../data/metadata_tiputini.csv'),by='camera')

  
yan = read.csv('../data/metrics_yanayacu.csv')|>
  within({
    path=image
    mass.m=NA
    mass.s=NA
    time = as.POSIXct(time)
    hour = hour(time)
    yday = yday(time)})

yan=subset(yan,order%in%unique(tip$order))


for(o in unique(yan$order)){
  sub=subset(tip,order==o)
  yan$mass.m[yan$order==o] = sample(sub$mass.m,sum(yan$order==o),replace=T)}

yan$mass.s = yan$mass.m*yan$abnd
yan = mutate(yan,mass.t=sum(mass.s[order!='All insects']),.by=image)
yan$mass.s[yan$order=='All insects'] = yan$mass.t[yan$order=='All insects']


yan = yan[order(yan$order),]
yan$order=factor(yan$order,levels=rev(unique(yan$order)))
yan$date = yan$time

write.csv(yan,'example_data.csv',row.names = F)

toagg = yan[c('abnd','rich','shan','date','order')]

e = expand.grid(date=unique(toagg$date),order=unique(toagg$order))|>
  transform(abnd=0,rich=0,shan=0)

a=rbind(toagg,e)|>
  summarise(abnd=max(abnd),rich=max(rich),shan=max(shan),.by=c(order,date))

a=a[order(a$date),]

agg = transform(a,date=as.POSIXct(floor(as.numeric(date)/3600*4)/4*3600))|>
summarise(
          abnd=mean(abnd),
          rich=mean(rich),
          shan=mean(shan),.by=c(date,order))|>
  within({lubridate::second(date)=1})|>
  pivot_longer(-c(date,order))

agg$order = reorder(agg$order,agg$value,decreasing = T)
agg = agg[order(agg$order),]

write.csv(agg,'C:/Users/Ari/Documents/scripts/AriGrele.github.io/LL examples/assets/test.csv',row.names = F)

library(ggplot2)
agg|>
ggplot(aes(date,value,color=name))+
  geom_point(stat='summary')+
  facet_wrap(.~reorder(order,value),scales='free')


summarise(a, 
          abnd=mean(abnd),
          rich=mean(rich),
          shan=mean(shan),.by=c(date,order))|>
  within({lubridate::second(date)=1})|>
  pivot_longer(-c(date,order))->q





