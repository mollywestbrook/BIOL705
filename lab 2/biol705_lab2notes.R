vector1 <- dbeta(x=seq(from=0, to=1, length.out=100),shape1=12, shape2=8)
vector1df <- as.data.frame(vector1)
vector1df$index = seq_along(vector1df$vector1)

ggplot(vector1df, aes(y=vector1, x=index))+
  geom_point()+
  theme_classic()

pbeta(q=0.6, shape1=12, shape2=8) #note: beta distribution has nothing to do with binomial, it's just continuous and ranges from 0:1
pbinom(q=0.6, size=35, prob=0.27)


####

#extra stuff from working on the lab

