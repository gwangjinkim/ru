# Fisher's exact test for r x c tables, whose p-values depend to the last bit on the order in which
# the network algorithm visits its nodes, with the hybrid approximation and too small workspaces.
h <- function(...) cat(sprintf("%a", c(...)), "\n")
f <- function(m, ...) tryCatch(h(fisher.test(m, ...)$p.value), error=function(e) cat("error:", conditionMessage(e), "\n"), warning=function(w) cat("warning:", conditionMessage(w), "\n"))
set.seed(5)
for (d in list(c(2,3),c(3,2),c(3,3),c(4,3),c(3,5),c(5,3),c(4,4),c(2,8),c(9,2),c(5,5),c(6,4)))
  for (l in c(1,2,4)) for (k in 1:4) { m <- matrix(rpois(prod(d), l), d[1]); if (all(rowSums(m)>0) && all(colSums(m)>0)) { f(m); f(m, hybrid=TRUE); f(m, workspace=7000); f(m,hybrid=TRUE,hybridPars=c(expect=2,percent=60,Emin=.5)) } else f(m) }
Job <- matrix(c(1,2,1,0, 3,3,6,1, 10,10,14,9, 6,7,12,11), 4, 4); f(Job)
MP6 <- rbind(c(1,2,2,1,1,0,1), c(2,0,0,2,3,0,0), c(0,1,1,1,2,7,3), c(1,1,2,0,0,0,1), c(0,1,1,1,1,0,0)); f(MP6); f(MP6, hybrid=TRUE)
f(rbind(c(1,8,5,4,4,2,2),c(5,3,3,4,3,1,0),c(10,1,4,0,0,0,0)))
f(matrix(c(40,30,20,50,60,30,20,10,40),3)); f(matrix(c(400,300,200,500,600,300,200,100,400),3)); f(matrix(c(400,300,200,500,600,300,200,100,400),3),workspace=2e7,hybrid=TRUE)
f(matrix(rpois(64,6),8)); f(matrix(rpois(64,60),8),hybrid=TRUE); f(matrix(rpois(100,1),10)); f(matrix(c(3000,1,2,4000,3,4,5000,5,6),3)); f(matrix(1:40,2),workspace=6000)
f(matrix(1:6,2),workspace=5000); f(matrix(1:6,2),workspace=9000);f(matrix(1:6,2),workspace=3); f(matrix(1:6,2),mult=2); f(matrix(rpois(20,9),4),workspace=5000); f(matrix(rpois(20,9),4),workspace=20000,mult=5)
f(matrix(c(1,2,0,3,4,0,5,1,2),3)); f(matrix(c(0,0,0,3,4,0,5,1,2),3)); f(matrix(c(0,1,3,0,4,0,0,1,2),3)); f(table(mtcars$cyl,mtcars$gear)); f(table(warpbreaks$tension,warpbreaks$breaks))
