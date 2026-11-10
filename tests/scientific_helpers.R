test_scientific_helpers <- function() {
 ids<-getFromNamespace('.ids','scwbNetworks')
 bad<-function(x){e<-tryCatch(ids(x),error=identity);stopifnot(inherits(e,'error'))}
 for(x in list(NA_character_,'','a\nb',1L,paste(rep('a',257L),collapse='')))bad(x)
 stopifnot(identical(ids(c(' a','a ','雪')),c(' a','a ','雪')))
 e<-tryCatch(ids(c('a','a'),TRUE),error=identity);stopifnot(inherits(e,'error'))
 rng<-getFromNamespace('.with_rng','scwbNetworks')
 set.seed(99);state<-.Random.seed;kind<-RNGkind()
 expected<-rng(17,rnorm(5));stopifnot(identical(state,.Random.seed),identical(kind,RNGkind()),identical(expected,rng(17,rnorm(5))))
 rm('.Random.seed',envir=.GlobalEnv);rng(17,rnorm(5));stopifnot(!exists('.Random.seed',.GlobalEnv,inherits=FALSE))
 TRUE
}
