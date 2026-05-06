library(entropy)
library(stringi)
source("functions.R") # various helper files
source("iterate_esn.R") # generate "self communication"
source("run_esn.R") # gather history

# setup to do sequence; for this paper, 1 per illustration
set.seed(42)
fac = seq(from=.25,to=1.75,length=16) # criticality value; eigen scaling for W
res_sz = seq(from=200,to=500,length=16)# c(500) # reservoir size
prime_sz = c(10) # tokens (letters) shown to start iteration
noise = c(0) # noise impulse (stochasticity in reservoir)
i = 1:20 # number to run on each parameter set
iterations = 3000 # tokens (letters) to generate post training
luce = Inf # Inf => simply choose max probability at token output
all_res = c()

params = expand.grid(fac, res_sz, i, prime_sz, noise, iterations, luce, stringsAsFactors = FALSE)
colnames(params) = c('fac','res_sz','i','prime_sz','noise', 'iterations', 'luce')
sample_path = paste("texts/green_eggs_and_ham.txt", sep = "/")
params$file = sample(sample_path, nrow(params), replace = TRUE)

for (i in 1 : nrow(params)) {
  print(i / nrow(params))
  p = params[i, ]
  source("run_parameter_set.R")
  all_res = rbind(all_res, data.frame(
    i = p$i,
    str_len = nchar(in_text),
    seed = p$seed,
    fac = p$fac,
    prime_sz = p$prime_sz,
    noise = p$noise,
    res_sz = p$res_sz,
    file = p$file,
    train_perf = train_perf,
    out_str = out_str,
    in_str = in_str,
    out_ent = out_ent,
    in_ent = in_ent,
    out_bigrams_in_in = out_bigrams_in_in
  ))
}
write.csv(all_res, "results.csv", row.names = FALSE)

# source('analysis.R')