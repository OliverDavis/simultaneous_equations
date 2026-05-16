## Functions to generate simultaneous equations

gen_eq <- function(max_x, max_y, max_nx, max_ny){
  x <- round(runif(1, -max_x, max_x))
  y <- round(runif(1, -max_y, max_y))
  
  nx1 <- round(runif(1, 1, max_nx))
  ny1 <- round(runif(1, 1, max_ny))
  
  ans1 <- nx1*x + ny1*y
  
  nx2 <- round(runif(1, 1, max_nx))
  ny2 <- round(runif(1, 1, max_ny))
  
  ans2 <- nx2*x - ny2*y
  
  line1 <- paste(ifelse(nx1==1, "",  nx1), "x + ", ifelse(ny1==1, "", ny1), "y = ", ans1, sep="")
  line2 <- paste(ifelse(nx2==1, "",  nx2), "x - ", ifelse(ny2==1, "", ny2), "y = ", ans2, sep="")
  line3 <- paste("x = ", x, ", y = ", y, sep="")
  
  out <- list(
    eq1_text = line1,
    eq2_text = line2,
    sol_text = line3,
    equation1 = c(nx1, ny1, ans1),
    equation2 = c(nx2, ny2, ans2),
    solution = c(x, y)
    )
  
  return(out)
    
}
  
gen_worksheet <- function(n=50, worksheet="questions.txt", solutions="answers.txt", max_x=10, max_y=10, max_nx=3, max_ny=3){
  
  for(i in 1:n){
    sim_eq <- gen_eq(max_x, max_y, max_nx, max_ny)
    
    cat(paste("Question", i), sim_eq$eq1_text, sim_eq$eq2_text, "", sep="\n", file=worksheet, append=TRUE)
    cat(paste("Question", i), sim_eq$eq1_text, sim_eq$eq2_text, sim_eq$sol_text, "", sep="\n", file=solutions, append=TRUE)
  }
  
}
  





