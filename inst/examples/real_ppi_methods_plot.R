# Code-native plots; fixed layout from the unchanged original real-source example.
plot_ppi_methods <- function(node,edges,prop,comm,toy_nodes,toy_edges,signed,positions,root) {
 ink<-'#183348';muted<-'#536878';xy<-as.matrix(positions[match(node$node_id,positions$node_id),c('x','y')])
 selected<-node$node_id %in% c('P49959','Q92878','O60934')
 draw<-function(fill,white=rep(FALSE,nrow(node))) {
  par(mar=c(1,1,1,1));plot.new();plot.window(xlim=c(0,1),ylim=c(0,1),xaxs='i',yaxs='i')
  for(i in seq_len(nrow(edges))){a<-match(edges$source[i],node$node_id);b<-match(edges$target[i],node$node_id);segments(xy[a,1],xy[a,2],xy[b,1],xy[b,2],col='#B8C5CC',lwd=1.3)}
  width<-strwidth(node$symbol,cex=.81,font=2)+.025;height<-strheight('M',cex=.81)+.014
  for(i in seq_len(nrow(node))){rect(xy[i,1]-width[i]/2,xy[i,2]-height/2,xy[i,1]+width[i]/2,xy[i,2]+height/2,col=fill[i],border=if(selected[i])'#AD701A' else '#7492A2',lwd=if(selected[i])2.1 else .8);text(xy[i,1],xy[i,2],node$symbol[i],cex=.81,font=2,col=if(white[i])'white' else ink)}
 }
 export<-function(name,render,width=12.45,height=8.34){png(file.path(root,paste0(name,'.png')),width=round(width*180),height=round(height*180),res=180,bg='white');render();dev.off();pdf(file.path(root,paste0(name,'.pdf')),width=width,height=height,useDingbats=FALSE);render();dev.off()}
 values<-prop$node_scores$net[match(node$node_id,prop$node_scores$node_id)]
 palette<-colorRampPalette(c('#F0F5F7','#9DD2D6','#367E96','#163F5F'))(101)
 index<-if(max(values)>0)1L+round(sqrt(pmax(values,0)/max(values))*100) else rep(1,nrow(node))
 luminance<-function(hex){rgb<-col2rgb(hex)/255;lin<-ifelse(rgb<=.04045,rgb/12.92,((rgb+.055)/1.055)^2.4);colSums(lin*c(.2126,.7152,.0722))}
 lum<-luminance(palette[index]);light_text<-1.05/(lum+.05)>(lum+.05)/(luminance(ink)+.05)
 propagation<-function(){par(oma=c(3,1,4.5,1),family='sans',fg=ink);layout(matrix(c(1,1,2,1,1,2),2,byrow=TRUE),widths=c(1,1,.7));draw(palette[index],light_text)
  plot.new();plot.window(xlim=c(0,1),ylim=c(0,1));text(0,.97,'Illustrative continuous prior',adj=c(0,1),font=2,cex=1.05)
  text(0,.88,'MRE11 = 1.00\nRAD50 = 0.50\nNBN = 0.25',adj=c(0,1),cex=.95)
  text(0,.65,sprintf('Restart = 0.15\nCombined output mass = %.2f\nAbsorbing dangling states',sum(values)),adj=c(0,1),cex=.88)
  for(i in 1:100)rect(.04,.17+(i-1)*.0025,.16,.17+i*.0025,col=palette[i],border=NA)
  text(.22,.17,'0',adj=0,cex=.9);text(.22,.42,sprintf('%.3f (max)',max(values)),adj=0,cex=.9)
  text(0,.10,'Node color: propagated score\nSquare-root color scale\nGold border: MRN prior',adj=c(0,1),cex=.82)
  mtext('Diffusion of an illustrative prior on real PPI edges',outer=TRUE,side=3,line=2.4,adj=.01,font=2,cex=1.45)
  mtext('41 human proteins · 42 simple unsigned physical-interaction pairs · fixed layout',outer=TRUE,side=3,line=.9,adj=.01,cex=.96,col=muted)
  mtext('Scores are chosen demonstration values, not experimental measurements, DE, evidence strength or a discovered signature.',outer=TRUE,side=1,line=.5,adj=.01,cex=.82,col=muted)
  mtext('One unit-strength edge per retained unordered non-loop pair. IntAct / IMEx + UniProt, 10 Nov 2026 snapshot, CC BY 4.0.',outer=TRUE,side=1,line=1.7,adj=.01,cex=.8,col=muted)
 }
 export('ppi_propagation',propagation)
 ids<-comm$memberships$community_id[match(node$node_id,comm$memberships$node_id)];groups<-unique(ids);colors<-hcl.colors(length(groups),'Set3');ci<-match(ids,groups)
 community<-function(){par(oma=c(3,1,4.5,1),family='sans',fg=ink);layout(matrix(c(1,1,2,1,1,2),2,byrow=TRUE),widths=c(1,1,.7));draw(colors[ci])
  plot.new();plot.window(xlim=c(0,1),ylim=c(0,1));text(0,.97,'Weighted modularity Leiden',adj=c(0,1),font=2,cex=1.03)
  text(0,.88,sprintf('Unit strengths · resolution 1\nSeed 572 · 4 iterations\nQ = %.3f · %d groups',comm$run_summary$modularity,length(groups)),adj=c(0,1),cex=.88)
  sizes<-as.integer(table(factor(ids,levels=groups)))
  ys<-seq(.68,.18,length.out=length(groups))
  for(i in seq_along(groups)){rect(.02,ys[i]-.012,.10,ys[i]+.012,col=colors[i],border='#7492A2');text(.15,ys[i],sprintf('C%d: %d protein%s',i,sizes[i],if(sizes[i]==1)'' else 's'),adj=0,cex=.79)}
  text(0,.09,'Isolates remain singletons.\nGold border: same MRN prior.\nColor is a partition, not a function.',adj=c(0,1),cex=.8)
  mtext('A descriptive partition of the same real PPI panel',outer=TRUE,side=3,line=2.4,adj=.01,font=2,cex=1.45)
  mtext('Identical node positions and simple edges · no inferred interactions or regulatory signs',outer=TRUE,side=3,line=.9,adj=.01,cex=.96,col=muted)
  mtext('Communities depend on this handpicked panel, database coverage, projection, objective and resolution; no disease-module claim.',outer=TRUE,side=1,line=.5,adj=.01,cex=.80,col=muted)
  mtext('Physical association may reflect co-complex membership. IntAct / IMEx + UniProt, 10 Nov 2026 snapshot, CC BY 4.0.',outer=TRUE,side=1,line=1.7,adj=.01,cex=.80,col=muted)
 }
 export('ppi_communities',community)
 toy<-function(){par(oma=c(4.7,1,4,1),mar=c(4,3,2,1),family='sans',fg=ink);layout(matrix(1:2,1),widths=c(1,1.15))
  tx<-rbind(c(.12,.55),c(.50,.84),c(.88,.55),c(.50,.18));plot.new();plot.window(xlim=c(0,1),ylim=c(0,1));
  for(i in seq_len(nrow(toy_edges))){a<-match(toy_edges$source[i],toy_nodes$node_id);b<-match(toy_edges$target[i],toy_nodes$node_id);col<-if(toy_edges$sign[i]>0)'#367E96' else '#B54853';lab<-if(toy_edges$sign[i]>0)'+' else '-'
   if(a!=b){delta<-tx[b,]-tx[a,];len<-sqrt(sum(delta^2));start<-tx[a,]+delta/len*.065;end<-tx[b,]-delta/len*.065;arrows(start[1],start[2],end[1],end[2],col=col,lwd=2,length=.12);mid<-(start+end)/2;text(mid[1],mid[2]+.045,lab,font=2,col=col,cex=1.3)}
   else {theta<-seq(.15,5.8,length.out=60);lx<-tx[a,1]+.095+.075*cos(theta);ly<-tx[a,2]-.035+.065*sin(theta);lines(lx,ly,col=col,lwd=2);arrows(lx[58],ly[58],lx[60],ly[60],col=col,lwd=2,length=.09);text(tx[a,1]+.20,tx[a,2]-.035,'-',col=col,font=2,cex=1.3)}
  }
  for(i in 1:4){rect(tx[i,1]-.045,tx[i,2]-.036,tx[i,1]+.045,tx[i,2]+.036,col='#E1EDF2',border='#367E96');text(tx[i,1],tx[i,2],toy_nodes$node_id[i],font=2)}
  mtext('Owned signed topology',side=3,line=.2,font=2,cex=1.1);legend('bottomleft',legend=c('Positive: preserve channel','Negative: swap channel'),col=c('#367E96','#B54853'),lty=1,lwd=2,bty='n',cex=.75)
  dat<-signed$node_scores;heights<-rbind(dat$positive,dat$negative,dat$net)
  par(mar=c(4,4.8,2,1),mgp=c(2.8,.75,0))
  barplot(heights,beside=TRUE,names.arg=dat$node_id,col=c('#4C9CB5','#CC6973','#455D72'),border=NA,ylim=c(min(heights)*1.3,max(heights)*1.35),axes=FALSE)
  axis(2,at=c(-.05,0,seq(.1,.6,.1)),las=1,cex.axis=.85);mtext('Channel mass / net score',side=2,line=3.1,cex=.85,las=0)
  abline(h=0,col='#8C9CA8');legend('topright',legend=c('Positive','Negative magnitude','Net'),fill=c('#4C9CB5','#CC6973','#455D72'),bty='n',cex=.79)
  mtext('Separate channels reveal cancellation',side=3,line=.2,font=2,cex=1.05)
  mtext('Signed diffusion semantics: an explicitly synthetic toy',outer=TRUE,side=3,line=1.8,adj=.01,font=2,cex=1.35)
  mtext('Seeds: A = +1, D = -0.25. Unit strengths; restart 0.2. Combined output mass 1.25; net can cancel.',outer=TRUE,side=1,line=.7,adj=.01,cex=.84,col=muted)
  mtext('Two negative hops restore the sign channel. Negative self-loop swaps channels. Absorbing dangling states preserve channels.',outer=TRUE,side=1,line=1.8,adj=.01,cex=.78,col=muted)
  mtext('No signs are assigned to physical PPI evidence. This is not an inferred regulatory network or causal biochemical model.',outer=TRUE,side=1,line=2.8,adj=.01,cex=.78,col=muted)
 }
 export('signed_toy',toy,width=12.45,height=6.9)
}
