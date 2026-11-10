# Static publication/export figure using igraph layouts and base graphics.
plot_real_ppi <- function(simple,node,edge,selected,neighbours,stat,root) {
 palette<-list(ink='#183348',muted='#536878',panel='#F5F8FA',node='#E1EDF2',border='#7397A7',selected='#F3BD62',selected_border='#A66A19',direct='#416F88',association='#A8B8C1')
 symbol<-setNames(node$symbol,node$node_id)
 saved<-if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv) else NULL
 on.exit(if(is.null(saved)){if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)}else assign('.Random.seed',saved,.GlobalEnv),add=TRUE)
 set.seed(572L)
 xy<-igraph::layout_with_fr(simple,niter=2500,grid='nogrid')
 for(k in 1:2)xy[,k]<-(xy[,k]-min(xy[,k]))/diff(range(xy[,k]))*.84+.08
 # Resolve label boxes deterministically; this changes layout only, not edges.
 labels<-unname(symbol[igraph::V(simple)$name]);width<-pmax(.065,nchar(labels)*.012+.027);height<-.036
 for(iter in 1:300)for(i in seq_len(nrow(xy)-1L))for(j in seq.int(i+1L,nrow(xy))) {
  delta<-xy[i,]-xy[j,];overx<-(width[i]+width[j])/2+.013-abs(delta[1]);overy<-height+.018-abs(delta[2])
  if(overx>0&&overy>0){axis<-if(overx<overy)1L else 2L;step<-if(axis==1L)overx else overy;sgn<-if(delta[axis]>=0)1 else -1;xy[i,axis]<-xy[i,axis]+sgn*step*.51;xy[j,axis]<-xy[j,axis]-sgn*step*.51}
 }
 for(k in 1:2)xy[,k]<-(xy[,k]-min(xy[,k]))/diff(range(xy[,k]))*.84+.08
 write.table(data.frame(node_id=igraph::V(simple)$name,symbol=labels,x=xy[,1],y=xy[,2]),file.path(root,'network_layout.tsv'),sep='\t',quote=FALSE,row.names=FALSE)
 pairkey<-function(a,b)paste(pmin(a,b),pmax(a,b),sep=':')
 types<-lapply(split(seq_len(nrow(edge)),pairkey(edge$source,edge$target)),function(i)if(any(edge$direct_interaction[i]))'direct' else if(all(edge$spoke_expanded[i]))'spoke' else 'association')
 draw_network<-function(graph,coords,small=FALSE) {
  ids<-igraph::V(graph)$name;lab<-unname(symbol[ids]);es<-igraph::as_edgelist(graph,names=TRUE)
  plot.new();plot.window(xlim=c(0,1),ylim=c(0,1),xaxs='i',yaxs='i')
  if(nrow(es))for(i in seq_len(nrow(es))) {
   a<-match(es[i,1],ids);b<-match(es[i,2],ids);type<-types[[pairkey(es[i,1],es[i,2])]]
   segments(coords[a,1],coords[a,2],coords[b,1],coords[b,2],col=if(type=='direct')palette$direct else palette$association,lwd=if(small)1.7 else 1.25,lty=if(type=='spoke')3 else if(type=='association')2 else 1)
  }
  cex<-if(small).92 else .77
  w<-strwidth(lab,cex=cex,font=2)+.025;h<-strheight('M',cex=cex)+.014
  for(i in seq_along(ids)){sel<-ids[i] %in% selected;rect(coords[i,1]-w[i]/2,coords[i,2]-h/2,coords[i,1]+w[i]/2,coords[i,2]+h/2,col=if(sel)palette$selected else palette$node,border=if(sel)palette$selected_border else palette$border,lwd=if(sel)1.6 else .8);text(coords[i,1],coords[i,2],lab[i],cex=cex,font=2,col=palette$ink)}
 }
 neighbourhood<-igraph::induced_subgraph(simple,neighbours)
 set.seed(572L);nx<-igraph::layout_with_kk(neighbourhood)
 for(k in 1:2)nx[,k]<-(nx[,k]-min(nx[,k]))/max(diff(range(nx[,k])),1e-8)*.7+.15
 render<-function() {
  par(oma=c(2.5,1,4.6,1),mar=c(0,0,0,0),family='sans',fg=palette$ink)
  layout(matrix(c(1,1,2,1,1,3),nrow=2,byrow=TRUE),widths=c(1,1,1.05),heights=c(1,1))
  draw_network(simple,xy)
  mtext('41-protein eligible panel',side=3,line=-1.2,adj=.02,font=2,cex=.9)
  draw_network(neighbourhood,nx,small=TRUE)
  mtext('MRN one-hop neighbourhood',side=3,line=-1,cex=.95,font=2)
  mtext(sprintf('%d proteins · %d simple pairs',igraph::vcount(neighbourhood),igraph::ecount(neighbourhood)),side=1,line=-.8,cex=.8)
  plot.new();plot.window(xlim=c(0,1),ylim=c(0,1))
  text(0,.96,'How to read this example',adj=c(0,1),font=2,cex=1.03)
  rect(.02,.80,.09,.86,col=palette$selected,border=palette$selected_border);text(.13,.83,'Preselected MRN complex',adj=0,cex=.86)
  rect(.02,.69,.09,.75,col=palette$node,border=palette$border);text(.13,.72,'Other fixed-panel proteins',adj=0,cex=.86)
  for(i in 1:3){y<-.60-(i-1)*.085;segments(.02,y,.1,y,col=if(i==1)palette$direct else palette$association,lty=c(1,2,3)[i],lwd=1.5);text(.13,y,c('Direct-interaction evidence','Physical-association evidence','Spoke-only association')[i],adj=0,cex=.8)}
  text(0,.29,sprintf('Observed MRN LCC: %d of 3\n499 degree-matched draws\nPanel-conditional tail: %.3f',stat$summary$largest_component,stat$summary$empirical_p),adj=c(0,1),cex=.9)
  text(0,.035,'Known complex; not a DE signature.\nNo whole-interactome enrichment claim.',adj=c(0,0),cex=.8,col=palette$muted)
  mtext('DNA-break sensing in a real interaction panel',outer=TRUE,side=3,line=2.4,adj=.01,font=2,cex=1.5)
  mtext('Human IntAct / IMEx snapshot · 10 Nov 2026 · accession identities, gene-symbol labels',outer=TRUE,side=3,line=.9,adj=.01,cex=.94,col=palette$muted)
  mtext(sprintf('%d evidence rows -> %d unweighted non-loop pairs. All 41 panel proteins remain eligible, including isolates.',nrow(edge),igraph::ecount(simple)),outer=TRUE,side=1,line=.5,adj=.01,cex=.82,col=palette$muted)
  mtext('Physical association can reflect co-complex membership. Source graph retains loops and parallel evidence. IntAct + UniProt: CC BY 4.0.',outer=TRUE,side=1,line=1.6,adj=.01,cex=.76,col=palette$muted)
 }
 grDevices::png(file.path(root,'dna_repair_network.png'),width=2240,height=1500,res=180,bg='white');render();dev.off()
 grDevices::pdf(file.path(root,'dna_repair_network.pdf'),width=12.45,height=8.34,useDingbats=FALSE);render();dev.off()
 nullplot<-function(){par(mar=c(6.0,4.4,4.8,1.5),family='sans',col.axis=palette$muted,col.lab=palette$ink);freq<-table(factor(stat$null_stats$largest_component,levels=1:3));bp<-barplot(freq,col=palette$node,border=palette$border,xlab='',ylab='Number of draws (499 total)',ylim=c(0,max(freq)*1.16));j<-stat$summary$largest_component;arrows(bp[j],as.numeric(freq[j])+max(freq)*.18,bp[j],as.numeric(freq[j])+4,length=.09,col=palette$selected_border,lwd=2);text(bp[j],as.numeric(freq[j])+max(freq)*.21,paste('Observed MRN =',j),pos=3,cex=.9,col=palette$selected_border);title('A panel-conditional degree-matched reference',line=2.6,cex.main=1.15,col.main=palette$ink);mtext(sprintf('Inclusive +1 tail p = %.3f; resolution 1/500. Approximate log2 degree bins.',stat$summary$empirical_p),side=3,line=1.1,cex=.87,col=palette$muted);mtext('Largest connected component among 3 sampled proteins',side=1,line=2.6,cex=.9,col=palette$ink);mtext('Fixed repair panel + known complex + database ascertainment: descriptive, not discovery.',side=1,line=4.6,cex=.75,col=palette$muted)}
 grDevices::png(file.path(root,'conditional_null.png'),width=1584,height=1000,res=180,bg='white');nullplot();dev.off()
 grDevices::pdf(file.path(root,'conditional_null.pdf'),width=8.8,height=5.56,useDingbats=FALSE);nullplot();dev.off()
}
