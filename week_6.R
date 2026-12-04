#R course for beginners
#week 6
#Ori Jackont
#323103788
#### ASSIGMENT WEEK 6####
#Part_1
#1.save
files_names = dir("26fdccfe-stroop_data/stroop_data", full.names = TRUE)
df = data.frame()
#2.join
for (file in files_names) {
  temp_data = read.csv(file)
  df = rbind(df, temp_data)
}
#3.count
length(unique(df$subject))
length(unique(df$condition))
#4.summary
total=sum(is.na(df$rt))
precent=total/length(df$rt)
#5.histogram
hist(df$rt[df$condition=="congruent"])
hist(df$rt[df$condition=="incongruent"])
#Part_2
#1.create_function
nonordinay=function(a){
  meana=mean(a,na.rm= TRUE)
  sda=sd(a,na.rm = TRUE)
  b=a>(meana+2*sda)
  return(b)    
  }
#2.for_loop
for(i in df$subject){
  df$nonordinary[i]=nonordinay(df$rt[i])
}