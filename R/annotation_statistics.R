# Fixed-graph annotation randomization. Storage and graph authority remain SDK-owned.
.annotation_params <- function(p) {
  .scalar(p$draws,'draws',2,100000);.scalar(p$seed,'seed',0,2147483647)
  if(p$draws!=floor(p$draws)||p$seed!=floor(p$seed)).fail('draws and seed must be integers')
  if(!p$missing %in% c('error','omit')).fail('Unsupported missing policy')
}
.annotation_domain <- function(g,t,p,columns,numeric=FALSE) {
  if(!is.data.frame(t)||anyDuplicated(names(t))).fail('Annotations require a table with unique column names')
  ids<-.ids(.column(t,p$node_id_column),TRUE)
  if(any(!ids %in% g$nodes)).fail('Annotation keys outside graph node universe')
  .memory(as.numeric(object.size(g))*3+as.numeric(object.size(t))*3+
    length(g$nodes)*(1024+length(columns)*128)+length(g$edges)*128,p$memory_bytes)
  ix<-match(g$nodes,ids);reason<-rep('',length(ix));reason[is.na(ix)]<-'missing_key'
  vals<-lapply(columns,function(col) {
    v<-.column(t,col)
    if(numeric) {
      if(!is.numeric(v)||is.object(v)||any(is.nan(v)|(!is.na(v)&!is.finite(v))))
        .fail('Numeric annotations must be plain numeric without NaN/Inf')
    } else if(!is.character(v)||is.object(v)||any(!is.na(v)&(!nzchar(v)|!validUTF8(v))))
      .fail('Labels must be nonempty UTF-8 character values or NA')
    v[ix]
  });names(vals)<-columns
  absent<-Reduce(`|`,lapply(vals,is.na));reason[reason==''&absent]<-'missing_value'
  strata<-rep('all',length(ix))
  if(!is.null(p$stratum_column)) {
    v<-.column(t,p$stratum_column)
    if(!is.character(v)||is.object(v)||any(!is.na(v)&(!nzchar(v)|!validUTF8(v))))
      .fail('Strata must be nonempty UTF-8 character values or NA')
    strata<-v[ix];reason[reason==''&is.na(strata)]<-'missing_stratum'
  }
  keep<-reason==''
  if(any(!keep)&&p$missing=='error').fail(sprintf('Missing annotations for %d graph nodes; choose missing=omit explicitly',sum(!keep)))
  groups<-unname(split(seq_len(sum(keep)),strata[keep]))
  list(values=lapply(vals,`[`,keep),groups=groups,keep=keep,strata=strata[keep],
    nodes=data.frame(node_id=g$nodes,included=keep,exclusion=ifelse(keep,'included',reason),permutation_stratum=strata,stringsAsFactors=FALSE))
}
.annotation_edges <- function(g,keep,p) {
  w<-.edge_numeric(g,p$weight_attribute)
  if(any(w<0)).fail('Annotation edge strengths must be nonnegative')
  .finite_sum(w,'annotation input strength')
  odd<-seq_along(g$edges)*2L-1L
  a<-match(g$inode[odd],g$nodes);b<-match(g$inode[odd+1L],g$nodes)
  use<-keep[a]&keep[b];map<-integer(length(keep));map[keep]<-seq_len(sum(keep))
  list(a=map[a[use]],b=map[b[use]],w=w[use],input_loops=sum(a==b),excluded=sum(!use))
}
.permute_index <- function(groups,n) {
  ix<-seq_len(n)
  for(gr in groups)if(length(gr)>1L)ix[gr]<-gr[sample.int(length(gr))]
  ix
}
.null_stream <- function(observed,draw,groups,n,p) {
  mu<-m2<-upper<-lower<-numeric(length(observed))
  .with_rng(p$seed,for(i in seq_len(p$draws)) {
    v<-draw(.permute_index(groups,n))
    if(any(!is.finite(v))).fail('Nonfinite permutation statistic')
    delta<-v-mu;mu<-mu+delta/i;m2<-m2+delta*(v-mu)
    if(any(!is.finite(mu))||any(!is.finite(m2))).fail('Nonfinite online null moments')
    # Small round-off tolerance preserves inclusive tails under algebraic ties.
    tol<-64*.Machine$double.eps*pmax(abs(observed),abs(v))
    upper<-upper+(v>=observed-tol);lower<-lower+(v<=observed+tol)
  })
  sd<-sqrt(pmax(0,m2)/(p$draws-1));valid<-sd>64*.Machine$double.eps*pmax(abs(mu),abs(observed))
  pu<-(1+upper)/(p$draws+1);pl<-(1+lower)/(p$draws+1)
  ci<-function(k,side) {
    if(side=='low')ifelse(k==0,0,stats::qbeta(.025,pmax(k,1),p$draws-k+1))
    else ifelse(k==p$draws,1,stats::qbeta(.975,k+1,pmax(p$draws-k,1)))
  }
  out<-data.frame(null_mean=mu,null_sd=sd,effect=observed-mu,z=ifelse(valid,(observed-mu)/sd,NA_real_),
    upper_exceedances=as.integer(upper),lower_exceedances=as.integer(lower),
    p_upper=ifelse(valid,pu,NA_real_),p_lower=ifelse(valid,pl,NA_real_),
    p_two_sided=ifelse(valid,pmin(1,2*pmin(pu,pl)),NA_real_),
    upper_tail_ci_low=ci(upper,'low'),upper_tail_ci_high=ci(upper,'high'),
    lower_tail_ci_low=ci(lower,'low'),lower_tail_ci_high=ci(lower,'high'),
    inference_status=ifelse(valid,'ok','invariant_sampled_null'),stringsAsFactors=FALSE)
  for(tail in c('upper','lower','two_sided'))out[[paste0('p_adjusted_',tail)]]<-
    stats::p.adjust(out[[paste0('p_',tail)]],method='BH',n=length(observed))
  out
}
.annotation_summary <- function(g,d,e,p) {
  sizes<-lengths(d$groups)
  data.frame(input_nodes=length(g$nodes),included_nodes=sum(d$keep),excluded_nodes=sum(!d$keep),
    input_edges=length(g$edges),included_edges=length(e$w),excluded_edges=e$excluded,
    input_loops=e$input_loops,included_loops=sum(e$a==e$b),direction=g$direction,
    weight_attribute=if(is.null(p$weight_attribute))NA_character_ else p$weight_attribute,
    missing=p$missing,permutation_domain=if(is.null(p$stratum_column))'unrestricted' else 'within_supplied_strata',
    strata=length(sizes),singleton_strata=sum(sizes==1L),draws=as.integer(p$draws),seed=as.integer(p$seed),
    rng='Mersenne-Twister/Inversion/Rejection; caller state restored',
    tails='inclusive_plus_one; two_sided=2*min(one_sided), capped at 1',
    tail_comparison_tolerance='64*machine_epsilon*max(abs(observed),abs(draw)); label mass normalized by total before inference',
    one_sided_resolution=1/(p$draws+1),two_sided_resolution=2/(p$draws+1),
    uncertainty='95% Clopper-Pearson intervals for underlying inclusive tail probabilities',
    adjustment='BH separately per upper/lower/two-sided family; undefined members included in family size',
    null_preserves='graph, strengths, joint annotation distribution within strata; no other confounders',stringsAsFactors=FALSE)
}
.label_enrichment <- function(g,t,p) {
  .annotation_params(p)
  d<-.annotation_domain(g,t,p,p$label_column)
  labels<-d$values[[1L]]
  categories<-as.character(unlist(p$categories,use.names=FALSE))
  if(!length(categories))categories<-sort(unique(labels),method='radix')
  categories<-.ids(categories,TRUE)
  if(!length(categories)).fail('At least one declared or observed category required')
  if(any(!labels %in% categories)).fail('Observed label outside declared categories')
  k<-length(categories);.memory(as.double(k)*k*2048,p$memory_bytes)
  # Full grid in stable declared category order, upper triangle only if undirected.
  pairs<-expand.grid(a=seq_len(k),b=seq_len(k));if(g$direction=='undirected')pairs<-pairs[pairs$a<=pairs$b,,drop=FALSE]
  key<-pairs$a+(pairs$b-1L)*k;lookup<-integer(k*k);lookup[key]<-seq_len(nrow(pairs))
  e<-.annotation_edges(g,d$keep,p);code<-match(labels,categories)
  pair_index<-function(x) {
    a<-x[e$a];b<-x[e$b]
    if(g$direction=='undirected'){tmp<-pmin(a,b);b<-pmax(a,b);a<-tmp}
    lookup[a+(b-1L)*k]
  }
  mass_scale<-if(length(e$w)&&sum(e$w)>0)sum(e$w) else 1
  normalized_weight<-e$w/mass_scale
  calc<-function(x).accumulate(normalized_weight,pair_index(x),nrow(pairs))
  observed<-calc(code);if(any(!is.finite(observed))).fail('Nonfinite observed pair mass')
  null<-.null_stream(observed,function(ix)calc(code[ix]),d$groups,length(code),p)
  observed<-observed*mass_scale
  for(nm in c('null_mean','null_sd','effect'))null[[nm]]<-null[[nm]]*mass_scale
  if(any(!is.finite(as.matrix(null[c('null_mean','null_sd','effect')])))).fail('Nonfinite rescaled pair null moments')
  out<-data.frame(label_from=categories[pairs$a],label_to=categories[pairs$b],
    nodes_from=as.integer(tabulate(code,nbins=k)[pairs$a]),nodes_to=as.integer(tabulate(code,nbins=k)[pairs$b]),
    observed_edges=as.integer(tabulate(pair_index(code),nbins=nrow(pairs))),observed_mass=observed,
    null,ratio=ifelse(null$null_mean>0,observed/null$null_mean,NA_real_),stringsAsFactors=FALSE)
  sm<-.annotation_summary(g,d,e,p)
  movable<-vapply(d$groups,function(ix)length(unique(code[ix]))>1L,logical(1))
  sm$movable_nodes<-sum(lengths(d$groups)[movable]);sm$locked_strata<-sum(!movable)
  sm$pair_counting<-if(g$direction=='undirected')'one stored edge per unordered pair; loops once; parallels separately' else 'one stored edge per oriented pair; loops once; parallels separately'
  sm$adjustment_family_size<-nrow(pairs)
  list(pairs=out,node_domain=d$nodes,summary=sm)
}
.graph_label_enrichment <- function(readers,writers,params,context) {
  g<-.read_graph(readers$source(),params$memory_bytes)
  out<-.label_enrichment(g,readers$annotations()$table,params)
  for(n in names(out)).table(writers,n,out[[n]])
  invisible(NULL)
}

.numeric_autocorrelation <- function(g,t,p) {
  .annotation_params(p)
  if(g$direction!='undirected').fail(sprintf('Moran operation requires undirected graph; input direction=%s, edges=%d',g$direction,length(g$edges)))
  if(!p$normalization %in% c('row','raw')).fail('Unsupported Moran normalization')
  variables<-.ids(as.character(unlist(p$variables,use.names=FALSE)),TRUE)
  if(!length(variables)).fail('Select at least one numeric variable')
  d<-.annotation_domain(g,t,p,variables,numeric=TRUE)
  e<-.annotation_edges(g,d$keep,p)
  if(e$input_loops).fail(sprintf('Moran operation rejects diagonal loops; input loops=%d',e$input_loops))
  n<-sum(d$keep);v<-length(variables)
  .memory(as.numeric(object.size(g))*3+as.double(n)*v*512+length(e$w)*512,p$memory_bytes)
  # Preserve parallel strength through sparse duplicate summation, never flatten to binary.
  a<-c(e$a,e$b);b<-c(e$b,e$a);weight<-rep(e$w,2L)
  strength<-.accumulate(weight,a,n)
  if(any(!is.finite(strength))).fail('Nonfinite Moran row strength')
  positive<-weight>0;a<-a[positive];b<-b[positive];weight<-weight[positive]
  if(p$normalization=='row')weight<-weight/strength[a]
  W<-Matrix::sparseMatrix(i=a,j=b,x=weight,dims=c(n,n))
  S0<-.finite_sum(weight,'Moran S0')
  x<-matrix(unlist(d$values,use.names=FALSE),nrow=n,ncol=v)
  centers<-if(n)colMeans(x) else rep(NA_real_,v)
  z<-if(n)sweep(x,2L,centers,'-') else x
  ss<-colSums(z*z)
  if(n&&any(z!=0 & z*z<.Machine$double.xmin)).fail('Moran variance underflow or subnormal squared deviations; rescale variable explicitly')
  if(n&&any(!is.finite(centers))||any(!is.finite(ss))).fail('Nonfinite Moran centering or sum of squares')
  status<-rep('ok',v)
  if(n<3L)status[]<-'undefined_small_domain'
  else if(S0==0)status[]<-'undefined_zero_total_weight'
  else status[ss==0]<-'undefined_constant'
  valid<-which(status=='ok')
  lag<-as.matrix(W%*%z)
  if(any(!is.finite(lag))).fail('Nonfinite Moran spatial lag')
  observed<-rep(NA_real_,v);local<-matrix(NA_real_,nrow=n,ncol=v)
  if(length(valid)) {
    local[,valid]<-sweep(z[,valid,drop=FALSE]*lag[,valid,drop=FALSE],2L,ss[valid]/n,'/')
    observed[valid]<-colSums(local[,valid,drop=FALSE])/S0
    if(any(!is.finite(observed[valid]))||any(!is.finite(local[,valid,drop=FALSE]))).fail('Nonfinite observed Moran statistic')
  }
  # Empty template gives undefined variables NA moments/tails, never fabricated zero I/p.
  prototype_params<-p;prototype_params$draws<-2L
  prototype<-.null_stream(rep(0,v),function(ix)rep(0,v),list(),0L,prototype_params)
  for(nm in names(prototype))if(nm!='inference_status')prototype[[nm]][]<-NA
  prototype$inference_status<-status
  if(length(valid)) {
    zv<-z[,valid,drop=FALSE]
    calc<-function(ix) {
      draw<-zv[ix,,drop=FALSE]
      n/S0*colSums(draw*as.matrix(W%*%draw))/ss[valid]
    }
    streamed<-.null_stream(observed[valid],calc,d$groups,n,p)
    prototype[valid,]<-streamed
  }
  for(tail in c('upper','lower','two_sided'))prototype[[paste0('p_adjusted_',tail)]]<-
    stats::p.adjust(prototype[[paste0('p_',tail)]],method='BH',n=v)
  # Report data-dependent immobility separately from Monte Carlo invariance.
  movable<-vapply(seq_len(v),function(j)sum(lengths(d$groups)[vapply(d$groups,function(ix)length(unique(x[ix,j]))>1L,logical(1))]),integer(1))
  stats<-data.frame(variable=variables,statistic='global_Moran_I',observed_I=observed,
    n=as.integer(n),S0=S0,normalization=p$normalization,isolates=sum(strength==0),
    locked_strata=vapply(seq_len(v),function(j)sum(vapply(d$groups,function(ix)length(unique(x[ix,j]))<=1L,logical(1))),integer(1)),
    mean=centers,sum_squared_deviations=ss,movable_nodes=movable,prototype,stringsAsFactors=FALSE)
  node_ids<-g$nodes[d$keep]
  quadrant<-function(j) {
    q<-rep('zero_or_isolate',n);pos<-z[,j]>0;neg<-z[,j]<0;lp<-lag[,j]>0;ln<-lag[,j]<0
    q[pos&lp]<-'high_high';q[neg&ln]<-'low_low';q[pos&ln]<-'high_low';q[neg&lp]<-'low_high';q
  }
  locals<-data.frame(node_id=rep(node_ids,v),variable=rep(variables,each=n),
    value=as.vector(x),centered_value=as.vector(z),spatial_lag=as.vector(lag),
    local_I=as.vector(local),quadrant=as.vector(vapply(seq_len(v),quadrant,character(n))),
    isolate=rep(strength==0,v),inference=rep('descriptive_only_no_local_test',n*v),stringsAsFactors=FALSE)
  sm<-.annotation_summary(g,d,e,p)
  sm$normalization<-p$normalization;sm$S0<-S0;sm$n<-n;sm$isolates<-sum(strength==0)
  sm$variables<-v;sm$adjustment_family_size<-v
  sm$pair_counting<-'undirected strength in both arcs; parallel strengths summed; loops rejected'
  sm$isolate_policy<-'retained; zero lag; included in mean/variance/n; spdep adjust.n=FALSE'
  sm$local_convention<-'population variance SS/n; mlvar=TRUE; adjust.x=FALSE; descriptive only'
  sm$local_global_identity<-'mean(local_I)=S0/n*global_I'
  list(statistics=stats,local_contributions=locals,node_domain=d$nodes,summary=sm)
}
.graph_numeric_autocorrelation <- function(readers,writers,params,context) {
  g<-.read_graph(readers$source(),params$memory_bytes)
  out<-.numeric_autocorrelation(g,readers$annotations()$table,params)
  for(n in names(out)).table(writers,n,out[[n]])
  invisible(NULL)
}
