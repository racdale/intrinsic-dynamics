# prepare input data

fpath = p$file
in_text = readChar(fpath, nchars = file.info(fpath)$size)
# in_text = paste0(stri_rand_lipsum(2), collapse=' ')
p$seed = sample(1:10000,1) # so we can reconstruct exactly
print(p$seed)

all = make_text_input(in_text)
data_in = all$data
codes = all$codes
data_out = data_in[2:nrow(data_in), ] # prediction then generation
data_in = data_in[1:(nrow(data_in) - 1), ]

esn = build_esn(
  sz = p$res_sz, in_size = length(codes), fac = p$fac,
  input_bias = 1, working_memory = 0.0, seed = p$seed 
)
# nb: "working memory" an exploratory feature; not used here

# get history of reservoir; train with OLS regression

info = run_esn(
  esn,
  iterations = nrow(data_in),
  inputs = data_in,
  pass_input_to_history = FALSE,
  print_iteration = FALSE
)

esn$out = train_esn_readout(info$history, data_out)
train_perf = esn$out$performance

# let's generate! give it an initial trajectory setting

to_ix = p$prime_sz # let's "prime" the network
esn$iterate = iterate_esn(
  esn, iterations = p$iterations, pass_input_to_history = FALSE,
  luce = p$luce, initial_inputs = data_in[1:to_ix, ], noise = p$noise # NB: Luce
)

# some basic IT to compare:

out_indices = apply(esn$iterate$readouts, 1, which.max)
out_str = paste0(codes[out_indices], collapse = "")
out_words = unlist(strsplit(out_str, ' '))

in_indices = apply(data_in, 1, which.max)
in_str = paste0(codes[in_indices], collapse = "")
in_words = unlist(strsplit(in_str, ' '))

out_bigrams = table(
  apply(embed(out_words, 2)[, 2:1], 1, function(x) {
    paste(x, collapse = "-")
  })
)
out_ent = entropy::entropy(out_bigrams)

in_bigrams = table(
  apply(embed(in_words, 2)[, 2:1], 1, function(x) {
    paste(x, collapse = "-")
  })
)
in_ent = entropy::entropy(in_bigrams)

out_bigrams_in_in = mean(names(out_bigrams) %in% names(in_bigrams))
  
  
  