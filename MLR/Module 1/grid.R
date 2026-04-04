grd <- expand.grid(box1 = 0:6, box2 = 0:6, box3 = 0:6) 
head(grd) # how many 3 tuples can be made
dim(grd) # 343
7^3 # multiplication rule

multex <- grd[rowSums(grd) == 6,] # subset so that we see only multinomial experiments
head(multex)
dim(multex) # 28 different experiments possible

# Assume each box is equally likely 
# Each row of multex is a complete Multinom. experiment
p <- apply(X = multex, MARGIN = 1, FUN = dmultinom, prob = rep(1/3,3)) 
head(p)
sum(p) # 1 I hope


# Suppose (2,3,1) is what we get in an experiment
# test the NULL hypothesis that all categories are equally likely

pexp <- dmultinom(x = c(2,3,1), prob = c(1/3,1/3,1/3)) 
pexp

p[p <= pexp]
sum(p[p <= pexp]) # exact p_value

chisq.test(x = c(2,3,1)) # using chisq approximation and has a warning
