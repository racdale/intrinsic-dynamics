all_res = read.csv('results.csv')

all_res$mixing = 0
all_res$uniq_bigrams_out = 0
all_res$n_edges_out = 0
all_res$uniq_nontrain_bigs_out = 0

#
# get derivative measures, focusing on words/word sequences
#

for (i in 1:nrow(all_res)) {
  tmp = all_res[i,]
  
  words_in = unlist(strsplit(tmp$in_str, ' '))
  edges_in = apply(embed(words_in,2)[,2:1], 1, function(x){paste(x,collapse='-')})
  
  words_out = unlist(strsplit(tmp$out_str, ' '))
  words_out[words_out==''] = '#'
  edges_out = embed(words_out,2)[,2:1]
  unis_in_training = edges_out[,1] %in% words_in & edges_out[,2] %in% words_in
  edges_out = apply(edges_out, 1, function(x){paste(x,collapse='-')})
  bigs_in_training = edges_out %in% edges_in
  
  all_res$uniq_bigrams_out[i] = length(unique(edges_out))
  all_res$uniq_nontrain_bigs_out[i] = paste0(unique(edges_out[!bigs_in_training & unis_in_training]), collapse='|')
  all_res$n_edges_out[i] = length(edges_out)
  all_res$mixing[i] = mean(!bigs_in_training * unis_in_training) 
}

par(mar=c(5, 4, 4, 2) + 0.1)
# "mixing"
plot(all_res$fac, all_res$mixing * (all_res$uniq_bigrams_out/all_res$n_edges_out))

#
# raw count of attested items that are in unattested bigrams
#

plot(all_res$fac, 
     nchar(all_res$uniq_nontrain_bigs_out)-nchar(gsub('\\|','',all_res$uniq_nontrain_bigs_out)),
     bty='n',xaxt='n',
     xlab='Criticality parameter',
     ylab='Unattested bigram (word in training, bigram not)')
axis(side=1,at=c(0.25,.85,1,1.75))

#
# plot illustrations
#

# choose a few by hand that illustrate range of fac (criticality):
# 4, 4000
ix = order(nchar(all_res$uniq_nontrain_bigs_out), decreasing=T)[4]
tmp = all_res[ix,]

# in-relevant words
uniq_words_in = unique(words_in)
edges_in = embed(words_in,2)[,2:1] 

# out relevant words
words_out = unlist(strsplit(tmp$out_str, ' '))
words_out[words_out==''] = '#'
edges_out = embed(words_out,2)[,2:1] 
words_out = unique(words_out)
uniq_words = c(words_out[!(words_out%in%uniq_words_in)], uniq_words_in)

d = ceiling(sqrt(length(uniq_words))) # get grid size for word display

# let's get coords for plot
par(mar=c(0,0,0,0))
coords = expand.grid(1:d,1:d)[1:length(uniq_words),]
plot(c(0,d+1),c(0,d+1),col='white',bty='n',
     main='',xaxt='n',yaxt='n',xlab='',ylab='')
mtext(round(tmp$fac,2),side=3,-1,cex=.5)

for (i in 1:nrow(edges_out)) {
  l = rbind(coords[which(uniq_words==edges_out[i,1],),],
            coords[which(uniq_words==edges_out[i,2],),])
  
  in_training_f = which(edges_out[i,1] == edges_in[,1]) # get bigram sequences
  in_training_t = which(edges_out[i,2] == edges_in[,2])
  in_training_n = sum(in_training_f %in% in_training_t)
  in_training = T # default to in-training vs. bad word form
  if (length(in_training_f)>0 & length(in_training_t)>0) {
    if (in_training_n==0) {
      in_training = F
    }
  }
  # nb: red is unseen BIGRAM or POINT in training
  points(l[,1],l[,2],type='p',
         col=c('red','black')[1*(edges_out[i,] %in% uniq_words_in)+1])
  igraph:::igraph.Arrows(l[1,1],l[1,2],l[2,1],l[2,2],sh.lwd=1,
                         size=.5,width=.6,curve=runif(1)/2-1/4,
                         sh.col=c('#ff000066','#00000011')[1*in_training+1])
}
text(coords[,1],coords[,2]+.1,uniq_words,cex=.8,pos=4,
     col=c('red','black')[1*(uniq_words %in% uniq_words_in)+1])



