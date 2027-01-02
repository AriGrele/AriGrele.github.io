library(glue)
library(lubridate)
library(dplyr)
library(tidyr)
library(ggplot2)

frame_sort=function(data,vars,...){
  return(data[do.call(order,c(lapply(vars,\(x)data[,x]),list(...))),])}

study_data = read.csv('./data/example_data.csv')|>
  within({
    time = as.POSIXct(time,format = '%Y-%m-%d %H:%M:%S')
    hour = hour(time)
    yday = yday(time)
    mass.m=as.numeric(scale(mass.m,center=F))
    mass.s=as.numeric(scale(mass.s,center=F))
    })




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


glue('<div class="interior">Across the {l1[1]} images analyzed, a total estimated {l1[2]} insects were detected, with an average of {l1[3]} insects per image and {l1[4]} species per image.</div>')|>
  cat(file='./assets/l1.html')
glue('<div class="interior"><h3>Arthropod orders</h3>{paste(l2.5,collapse="")} {paste(l3.5,collapse="")}</div>')|>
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


###diversity by habitat####
averages = subset(study_data,order=="All insects")|>
  aggregate(cbind(abnd,rich,shan)~habitat,mean,data=_)

l4 = c()
responses = c('abnd'='Abundance','rich'='Richness','shan'="Shannon's diversity")
for(res in names(responses)){
  response = responses[res]
  
  sub = subset(study_data,order=="All insects")
  model = lm(sub[,res]~habitat,data=sub)
  s1 = summary.aov(model)
  
  p1 = s1[[1]]$`Pr(>F)`[1]<0.05
  
  parameters = coef(summary(model))
  
  
  if(p1){
    l4 = c(l4,glue("<h3>{response}</h3>{response} differed across Habitat. {response} averaged "))
    
    for(av in 1:nrow(averages)){
      if(av<nrow(averages)){l4 = c(l4,glue('{round(averages[av,res],1)} in {averages$habitat[av]}, '))}
      else{l4 = c(l4,glue('and {round(averages[av,res],1)} in {averages$habitat[av]}. '))}}
    
    intercept = unique(study_data$habitat)[1]
    row.names(parameters) = gsub('habitat','',row.names(parameters))
    
    check = parameters[-1,]
    check = check[check[,4]<0.05,]
    
    if(!is.null(nrow(check))){
      ratio = round(100*check[,1]/parameters[1,1],1)}
    else{
      ratio = round(100*check[1]/parameters[1,1],1)
      names(ratio) = row.names(parameters[-1,])[parameters[-1,4]<0.05]}
    
    for(r in 1:length(ratio)){
      l4 = c(l4,glue('{response} was {abs(ratio[r])}% {c("lower","higher")[(sign(ratio[r])+1)/2+1]} in {names(ratio)[r]} compared to {intercept}. '))}
  
  if(any(parameters[-1,4]>0.05)){l4 = c(l4,glue('There were no other significant differences. '))}
  }
  else{
    l4 = c(l4,glue('<h3>{response}</h3>{response} did not vary across Habitat. {response} averaged '))
    
    for(av in 1:nrow(averages)){
      if(av<nrow(averages)){l4 = c(l4,glue('{round(averages[av,res],1)} in {averages$habitat[av]}, '))}
      else{l4 = c(l4,glue('and {round(averages[av,res],1)} in {averages$habitat[av]}. '))}}}}

paste(c('<div class="interior">',l4,'</div>'),collapse = '')|>
  cat(file='./assets/l4.html')


####biomass by habitat####
averages = subset(study_data,order=="All insects")|>
  aggregate(cbind(mass.m,mass.s)~habitat,mean,data=_)

l5 = c()
responses = c('mass.m'='Arthropod size','mass.s'='Total estimated biomass')
for(res in names(responses)){
  response = responses[res]
  
  sub = subset(study_data,order=="All insects")
  model = lm(sub[,res]~habitat,data=sub)
  s1 = summary.aov(model)
  
  p1 = s1[[1]]$`Pr(>F)`[1]<0.05
  
  parameters = coef(summary(model))
  
  
  if(p1){
    l5 = c(l5,glue("<h3>{response}</h3>{response} differed across Habitat. {response} averaged "))
    
    for(av in 1:nrow(averages)){
      if(av<nrow(averages)){l5 = c(l5,glue('{round(averages[av,res],2)} in {averages$habitat[av]}, '))}
      else{l5 = c(l5,glue('and {round(averages[av,res],2)} in {averages$habitat[av]}. '))}}
    
    intercept = unique(study_data$habitat)[1]
    row.names(parameters) = gsub('habitat','',row.names(parameters))
    
    check = parameters[-1,]
    check = check[check[,4]<0.05,]
    
    if(!is.null(nrow(check))){
      ratio = round(100*check[,1]/parameters[1,1],1)}
    else{
      ratio = round(100*check[1]/parameters[1,1],1)
      names(ratio) = row.names(parameters[-1,])[parameters[-1,4]<0.05]}
    
    
    
    for(r in 1:length(ratio)){
      l5 = c(l5,glue('{response} was {abs(ratio[r])}% {c("lower","higher")[(sign(ratio[r])+1)/2+1]} in {names(ratio)[r]} compared to {intercept}. '))}
  
  if(any(parameters[-1,4]>0.05)){l5 = c(l5,glue('There were no other significant differences. '))}
  }
  else{
    l5 = c(l5,glue('<h3>{response}</h3>{response} did not vary across Habitat. {response} averaged '))
    
    for(av in 1:nrow(averages)){
      if(av<nrow(averages)){l5 = c(l5,glue('{round(averages[av,res],2)} in {averages$habitat[av]}, '))}
      else{l5 = c(l5,glue('and {round(averages[av,res],2)} in {averages$habitat[av]}. '))}}}}

paste(c('<div class="interior">',l5,'</div>'),collapse = '')|>
  cat(file='./assets/l5.html')



pal = c("#181C43","#B23727","#A8C1CB")

(subset(study_data[c('order','abnd','rich','shan','habitat')],order=="All insects",select=-order)|>
  pivot_longer(!habitat)|>
  ggplot(aes(habitat,value,color=name,fill=name))+
  geom_errorbar(stat='summary',width=.5,linewidth = 2,key_glyph = draw_key_rect,position=position_dodge(width=.5))+
  geom_point(stat='summary',size=4,pch=21,color='black',position=position_dodge(width=.5))+
  ylab("Metric value")+
  xlab('Habitat')+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity"))+
  scale_fill_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity")))|>
  ggsave('./assets/dh_diversity_figure.png',plot=_,width=7,height=7,scale=1,type='cairo-png');system2('open','./assets/dh_diversity_figure.png')


(subset(study_data[c('order','mass.m','mass.s','habitat')],order=="All insects",select=-order)|>
  pivot_longer(!habitat)|>
  ggplot(aes(habitat,value,color=name,fill=name))+
  geom_errorbar(stat='summary',width=.5,linewidth = 2,key_glyph = draw_key_rect,position=position_dodge(width=.5))+
  geom_point(stat='summary',size=4,pch=21,color='black',position=position_dodge(width=.5))+
  ylab("Metric value")+
  xlab('Habitat')+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass'))+
  scale_fill_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass')))|>
  ggsave('./assets/dh_biomass_figure.png',plot=_,width=7,height=7,scale=1,type='cairo-png');system2('open','./assets/dh_biomass_figure.png')







####diversity by day alone####
l6=c()
responses = c('abnd'='Abundance','rich'='Richness','shan'="Shannon's diversity")
for(res in names(responses)){
  response = responses[res]
  
  sub = subset(study_data,order=="All insects")
  model = lm(sub[,res]~yday,data=sub)
  s1 = summary.aov(model)
  
  p1 = s1[[1]]$`Pr(>F)`[1]<0.05
  
  parameters = coef(summary(model))
  ndays = diff(range(sub$yday))
  
  ratio = round(100*(parameters[2,1]/parameters[1,1]),2)
  final = round(ndays*100*(parameters[2,1]/parameters[1,1]),1)
  
  if(p1){
    l6 = c(l6,glue("<h3>{response}</h3>{response} changed over the sampling period. "))
    l6 = c(l6,glue('{response} {c("decreased","increased")[sign(ratio+1)/2+1]} {abs(ratio)}% per day for {ndays} days, with the end of the sampling period averaging {abs(final)}% {c("lower","higher")[sign(ratio+1)/2+1]} {response} than the begining'))}
  else{
    l6 = c(l6,glue("<h3>{response}</h3>{response} did not change over the sampling period. "))}
  }

paste(c('<div class="interior">',l6,'</div>'),collapse = '')|>
  cat(file='./assets/l6.html')

####biomass by day alone####
l7=c()
responses = c('mass.m'='Arthropod size','mass.s'='Total estimated biomass')
for(res in names(responses)){
  response = responses[res]
  
  sub = subset(study_data,order=="All insects")
  model = lm(sub[,res]~yday,data=sub)
  s1 = summary.aov(model)
  
  p1 = s1[[1]]$`Pr(>F)`[1]<0.05
  
  parameters = coef(summary(model))
  ndays = diff(range(sub$yday))
  
  ratio = round(100*(parameters[2,1]/parameters[1,1]),2)
  final = round(ndays*100*(parameters[2,1]/parameters[1,1]),1)
  
  if(p1){
    l7 = c(l7,glue("<h3>{response}</h3>{response} changed over the sampling period. "))
    l7 = c(l7,glue('{response} {c("decreased","increased")[sign(ratio+1)/2+1]} {abs(ratio)}% per day for {ndays} days, with the end of the sampling period averaging {abs(final)}% {c("lower","higher")[sign(ratio+1)/2+1]} {response} than the begining'))}
  else{
    l7 = c(l7,glue("<h3>{response}</h3>{response} did not change over the sampling period. "))}
}

paste(c('<div class="interior">',l7,'</div>'),collapse = '')|>
  cat(file='./assets/l7.html')


  
(subset(study_data[c('order','abnd','rich','shan','yday')],order=="All insects",select=-order)|>
  pivot_longer(!c(yday))|>
  ggplot(aes(yday,value,color=name,fill=name))+
  geom_point(stat='summary',alpha=.3,key_glyph = draw_key_rect,pch=21,color='white',size=3)+
  geom_line(stat='summary',alpha=.3,key_glyph = draw_key_rect)+
  geom_smooth(method=lm,linewidth=2,key_glyph = draw_key_rect)+
  ylab("Relative metric value")+
  xlab('Sample date')+
  scale_y_continuous(breaks=NULL)+
   site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity"))+
  scale_fill_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity")))|>
  ggsave('./assets/dt_diversity_figure.png',plot=_,width=7,height=7,scale=1,type='cairo-png');system2('open','./assets/dt_diversity_figure.png')


(subset(study_data[c('order','mass.m','mass.s','yday')],order=="All insects",select=-order)|>
  pivot_longer(!c(yday))|>
  ggplot(aes(yday,value,color=name,fill=name))+
  geom_point(stat='summary',alpha=.3,key_glyph = draw_key_rect,pch=21,color='white',size=3)+
  geom_line(stat='summary',alpha=.3,key_glyph = draw_key_rect)+
  geom_smooth(method=lm,linewidth=2,key_glyph = draw_key_rect)+
  ylab("Relative metric value")+
  xlab('Sample date')+
  scale_y_continuous(breaks=NULL)+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass'))+
  scale_fill_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass')))|>
  ggsave('./assets/dt_biomass_figure.png',plot=_,width=7,height=7,scale=1,type='cairo-png');system2('open','./assets/dt_biomass_figure.png')



####diversity by day and habitat####
l8=c('<h2>Differences in diversity over time and across Habitat</h2>')
responses = c('abnd'='Abundance','rich'='Richness','shan'="Shannon's diversity")
for(res in names(responses)){
  response = responses[res]
  
  sub = subset(study_data,order=="All insects")
  model = lm(sub[,res]~yday*habitat,data=sub)
  s1 = summary.aov(model)
  
  p1 = s1[[1]]$`Pr(>F)`[3]<0.05 ##check index in habitat splits section
  
  if(p1){
    parameters = coef(summary(model))
    ndays = diff(range(sub$yday))
    
    intercept = unique(study_data$habitat)[1]
    
    
    check = parameters[grepl(':',row.names(parameters)),]
    check = check[check[,4]<0.05,]
    
    row.names(check) = gsub('yday:habitat','',row.names(check))
    
    base = parameters[2,1]/parameters[1,1]
    
    if(!is.null(nrow(check))){
      ratio = round(100*(base+check[,1]/parameters[1,1]),2)}
    else{
      ratio = round(100*(base+check[1]/parameters[1,1]),2)
      names(ratio) = row.names(parameters)[parameters[,4]<0.05&grepl(':',row.names(parameters))]|>
        gsub('yday:habitat','',x=_)}
    
    base = round(base*100,2)
    
    
      l8 = c(l8,glue("The rate of change in {response} over the sampling period differed by Habitat. "))
      if(length(ratio)==1){l8 = c(l8,glue('{response} {c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]} '))}
      else{
      for(r in 1:length(ratio)){
      
        if(r==1){l8 = c(l8,glue('{response} {c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]}, '))}
        else{
          if(r==length(ratio)){l8 = c(l8,glue('and {c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]} '))}
          else{
            l8 = c(l8,glue('{c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]}, '))}
          }
        }}
      l8 = c(l8,glue('compared to a {abs(base)}% {c("decrease","increase")[sign(base+1)/2+1]} per day in {intercept}. '))
  }
  else{
    l8 = c(l8,glue("The rate of change in {response} over the sampling period did not differ across Habitat. "))}
}

paste(c('<div class="interior">',l8,'</div>'),collapse = '')|>
  cat(file='./assets/l8.html')



####diversity by day and habitat####
l9=c('<h2>Differences in biomass over time and across Habitat</h2>')
responses = c('mass.m'='Arthropod size','mass.s'='Total estimated biomass')
for(res in names(responses)){
  response = responses[res]
  
  sub = subset(study_data,order=="All insects")
  model = lm(sub[,res]~yday*habitat,data=sub)
  s1 = summary.aov(model)
  
  p1 = s1[[1]]$`Pr(>F)`[3]<0.05 ##check index in habitat splits section
  
  if(p1){
    parameters = coef(summary(model))
    ndays = diff(range(sub$yday))
    
    intercept = unique(study_data$habitat)[1]
    
    
    check = parameters[grepl(':',row.names(parameters)),]
    check = check[check[,4]<0.05,]
    
    row.names(check) = gsub('yday:habitat','',row.names(check))
    
    base = parameters[2,1]/parameters[1,1]
    
    if(!is.null(nrow(check))){
      ratio = round(100*(base+check[,1]/parameters[1,1]),2)}
    else{
      ratio = round(100*(base+check[1]/parameters[1,1]),2)
      names(ratio) = row.names(parameters)[parameters[,4]<0.05&grepl(':',row.names(parameters))]|>
        gsub('yday:habitat','',x=_)}
    
    base = round(base*100,2)
    
    
    l9 = c(l9,glue("The rate of change in {response} over the sampling period differed by Habitat. "))
    if(length(ratio)==1){l9 = c(l9,glue('{response} {c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]} '))}
    else{
      for(r in 1:length(ratio)){
        
        if(r==1){l9 = c(l9,glue('{response} {c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]}, '))}
        else{
          if(r==length(ratio)){l9 = c(l9,glue('and {c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]} '))}
          else{
            l9 = c(l9,glue('{c("decreased","increased")[(sign(ratio[r])+1)/2+1]} {abs(ratio[r])}% per day in {names(ratio)[r]}, '))}
        }
      }}
    l9 = c(l9,glue('compared to a {abs(base)}% {c("decrease","increase")[sign(base+1)/2+1]} per day in {intercept}. '))
  }
  else{
    l9 = c(l9,glue("The rate of change in {response} over the sampling period did not differ across Habitat. "))}
}

paste(c('<div class="interior">',l9,'</div>'),collapse = '')|>
  cat(file='./assets/l9.html')



(subset(study_data[c('time','order','abnd','rich','shan','habitat','yday')],order=="All insects",select=-order)|>
  transform(yday = lubridate::floor_date(time,'days'))|>
  subset(select=-time)|>
  pivot_longer(!c(habitat,yday))|>
  within({
    name = c('abnd'='Abundance','rich'='Richness','shan'="Shannon's diversity")[name]})|>
  ggplot(aes(yday,value,color=habitat,fill=habitat))+
  geom_point(stat='summary',alpha=.3,key_glyph = draw_key_rect,pch=21,color='white',size=3)+
  geom_line(stat='summary',alpha=.3,key_glyph = draw_key_rect)+
    geom_smooth(method=lm,linewidth=2,key_glyph = draw_key_rect)+
  ylab("Relative metric value")+
  xlab('Sample date')+
  scale_y_continuous(breaks=NULL)+
    facet_grid(.~name)+
    site_theme+
    theme(legend.position = 'bottom')+
    guides(fill='none')+
    labs(color='')+
    scale_color_manual(values=pal)+
    scale_fill_manual(values=pal))|>
  ggsave('./assets/dt_diversity.habitat_figure.png',plot=_,width=7,height=7,scale=1,type='cairo-png');system2('open','./assets/dt_diversity.habitat_figure.png')


(subset(study_data[c('order','mass.m','mass.s','time','habitat')],order=="All insects",select=-order)|>
  transform(yday = lubridate::floor_date(time,'days'))|>
  subset(select=-time)|>
  pivot_longer(!c(habitat,yday))|>
    within({
      name = c('mass.m'='Arthropod size','mass.s'='Total estimated biomass')[name]})|>
  ggplot(aes(yday,value,color=habitat,fill=habitat))+
  geom_point(stat='summary',alpha=.3,key_glyph = draw_key_rect,pch=21,color='white',size=3)+
  geom_line(stat='summary',alpha=.3,key_glyph = draw_key_rect)+
  geom_smooth(method=lm,linewidth=2,key_glyph = draw_key_rect)+
  ylab("Relative metric value")+
  xlab('Sample date')+
  scale_y_continuous(breaks=NULL)+
  facet_grid(.~name)+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal)+
  scale_fill_manual(values=pal))|>
  ggsave('./assets/dt_biomass.habitat_figure.png',plot=_,width=7,height=7,scale=1,type='cairo-png');system2('open','./assets/dt_biomass.habitat_figure.png')







####some by hour plots for the future####


subset(study_data[c('time','order','abnd','rich','shan')],order=="All insects",select=-order)|>
  transform(hour = lubridate::hour(time))|>
  subset(select=-time)|>
  pivot_longer(!c(hour))|>
  within({
    hour[hour<10]=hour[hour<10]+24
    hour=hour-18})|>
  subset(hour>0)|>
  ggplot(aes(hour,value,color=name,fill=name))+
  geom_point(stat='summary',alpha=1,key_glyph = draw_key_rect,pch=21,color='white',size=5)+
  geom_line(stat='summary',alpha=1,key_glyph = draw_key_rect,linewidth=2)+
  ylab("Relative metric value")+
  xlab('Hours after sundown')+
  scale_y_continuous(breaks=NULL)+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity"))+
  scale_fill_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity"))


subset(study_data[c('order','mass.m','mass.s','time')],order=="All insects",select=-order)|>
  transform(hour = lubridate::hour(time))|>
  subset(select=-time)|>
  pivot_longer(!c(hour))|>
  within({
    hour[hour<10]=hour[hour<10]+24
    hour=hour-18})|>
  subset(hour>0)|>
  ggplot(aes(hour,value,color=name,fill=name))+
  geom_point(stat='summary',alpha=1,key_glyph = draw_key_rect,pch=21,color='white',size=5)+
  geom_line(stat='summary',alpha=1,key_glyph = draw_key_rect,linewidth=2)+
  ylab("Relative metric value")+
  xlab('Hours after sundown')+
  scale_y_continuous(breaks=NULL)+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass'))+
  scale_fill_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass'))


subset(study_data[c('time','order','abnd','rich','shan','habitat')],order=="All insects",select=-order)|>
  transform(hour = lubridate::hour(time))|>
  subset(select=-time)|>
  pivot_longer(!c(habitat,hour))|>
  within({
    hour[hour<10]=hour[hour<10]+24
    hour=hour-18})|>
  subset(hour>0)|>
  ggplot(aes(hour,value,color=name,fill=name))+
  geom_point(stat='summary',alpha=1,key_glyph = draw_key_rect,pch=21,color='white',size=5)+
  geom_line(stat='summary',alpha=1,key_glyph = draw_key_rect,linewidth=2)+
  ylab("Relative metric value")+
  xlab('Hours after sundown')+
  scale_y_continuous(breaks=NULL)+
  facet_grid(.~habitat)+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity"))+
  scale_fill_manual(values=pal,breaks=c('abnd','rich','shan'),labels=c('Abundance','Richness',"Shannon's diversity"))


subset(study_data[c('order','mass.m','mass.s','time','habitat')],order=="All insects",select=-order)|>
  transform(hour = lubridate::hour(time))|>
  subset(select=-time)|>
  pivot_longer(!c(habitat,hour))|>
  within({
    hour[hour<10]=hour[hour<10]+24
    hour=hour-18})|>
  subset(hour>0)|>
  ggplot(aes(hour,value,color=name,fill=name))+
  geom_point(stat='summary',alpha=1,key_glyph = draw_key_rect,pch=21,color='white',size=5)+
  geom_line(stat='summary',alpha=1,key_glyph = draw_key_rect,linewidth=2)+
  ylab("Relative metric value")+
  xlab('Hours after sundown')+
  scale_y_continuous(breaks=NULL)+
  facet_grid(.~habitat)+
  site_theme+
  theme(legend.position = 'bottom')+
  guides(fill='none')+
  labs(color='')+
  scale_color_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass'))+
  scale_fill_manual(values=pal,breaks=c('mass.m','mass.s'),labels=c('Insect size','Total biomass'))



