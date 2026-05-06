train_esn_readout = function(history, targets) {
  reg = 1e-8  # reg'n coefficient

  w_out = t(targets) %*% history %*% solve(
     t(history) %*% history + reg * diag(ncol(history))
  )

  preds = history %*% t(w_out)
  perf = mean(max.col(targets) == max.col(preds))

  list(
      readout_weights = w_out,
      performance = perf,
      predictions = preds
    )
}

build_esn = function(sz = 100, in_size = 25, fac = 1.25,
                      input_bias = 0.6, connectivity = "random",
                      working_memory = 0, seed = 42) {
  set.seed(seed)
  
  w_in = make_weight_matrix(1 + in_size, sz, connectivity = "random")
  w = make_weight_matrix(sz, sz, connectivity = connectivity)
  
  rho_w = abs(eigen(w, only.values = TRUE)$values[1])
  w = w * fac / rho_w
  
  list(
    reservoir_states = matrix(rep(0, sz), ncol = 1),
    input_weights = w_in,
    reservoir_weights = w,
    input_bias = input_bias,
    working_memory = working_memory # nb: not tested in this paper; new feature not yet investigated
  )
}

# min-max scale
mxmn = function(x) {
  (x - min(x)) / (max(x) - min(x))
}

# probabilistic choice over vector
chooser = function(o, luce = NA) {
  if (is.na(luce)) {
    o
  } else if (luce == Inf) {
    ix = which.max(o)
    o = numeric(length(o))
    o[ix] = 1
    o
  } else {
    o[o<0] = 0
    o = o / sum(o)
    o = o ^ luce
    o = o / sum(o)
    ix = sample(1:length(o), 1, prob=o)
    o = numeric(length(o))
    o[ix] = 1
    o
  }
}

make_weight_matrix = function(x, y, connectivity = "random") {
  switch(connectivity,
         "random" = {
           matrix(runif(y * x, -0.5, 0.5), y)
         },
         "small-world" = {
           require(igraph)
           g <- watts.strogatz.game(
             1, size = x,
             nei = round(log(x)),
             p = 0.1
           )
           adj_matrix = matrix(get.adjacency(g), x)
           rand_matrix = matrix(runif(y * x, -0.5, 0.5), x)
           adj_matrix * rand_matrix
         },
         "normal" = {
           matrix(rnorm(y * x), y)
         }
  )
}

make_text_input = function(input, uniq_chars = c()) {
  input = iconv(input, "latin1", "UTF-8")
  input = tolower(gsub("\r", "", input))
  input = tolower(gsub("\n", " ", input))
  input = tolower(input)
  if (length(uniq_chars) == 0) {
    uniq_chars = sort(unique(unlist(strsplit(input, ""))))
  }
  
  char_list = unlist(strsplit(input, ""))
  n_chars = length(char_list)
  n_unique = length(uniq_chars)
  data_vec = matrix(0, nrow = n_chars, ncol = n_unique)
  
  for (i in 1:n_chars) {
    x = char_list[i]
    ix = which(x == uniq_chars)
    data_vec[i, ix] = 1
  }
  list(data = data_vec, codes = uniq_chars)
}

# for other string sequence types; synthetic
make_word = function(alpha_len, string_rg) {
  str_len = sample(string_rg[1]:string_rg[2], 1)
  chars = sample(c(0:alpha_len), str_len, replace = TRUE)
  paste(chars, collapse = "")
}

make_vocabulary = function(vocab_sz, string_rg, alpha_len) {
  ss = c()
  for (i in 1:vocab_sz) {
    s = make_word(alpha_len, string_rg)
    while (s %in% ss) {
      s = make_word(alpha_len, string_rg)
    }
    ss = c(ss, s)
  }
  c(ss, ".")
}
# paste(sample(make_vocabulary(25,c(1,4),5),1000,replace=T), collapse=' ')


