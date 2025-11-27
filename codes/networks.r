

#source('start.r')
#source('dataAdjustment.r')
library('igraph')


style = 5
pdf = TRUE

##### MATRIX #####

date = c(1982,1991,2001,2011,2020, 'period1', 'period2', 'period3', 'period4')[6]
if(date==1982){
	dateTxt = '1982-01-01'
}else if(date==1991){
	dateTxt = '1991-01-01'
}else if(date==2001){
	dateTxt = '2001-01-01'
}else if(date==2011){
	dateTxt = '2011-01-01'
}else if(date==2020){
	dateTxt = '2020-01-01'
}else if(date=='period1'){
	begin = '1982-01-01'
	end = '1990-12-01'
}else if(date=='period2'){
	begin = '1991-01-01'
	end = '2000-12-01'
}else if(date=='period3'){
	begin = '2001-01-01'
	end = '2010-12-01'
}else if(date=='period4'){
	begin = '2011-01-01'
	end = '2020-01-01'
}

if(is.numeric(date)){
	ind = (colnames(Y) == dateTxt)*seq(1:dim(Y)[2])
	ind = ind[ind!=0]
	W1 = W[[ind]] 
}else if(is.character(date)){
	ind = (colnames(Y) == begin)*seq(1:dim(Y)[2])
	indBeg = ind[ind!=0]
	ind = (colnames(Y) == end)*seq(1:dim(Y)[2])
	indEnd = ind[ind!=0]
	W1 = W[[1]]*0
	II = indBeg:indEnd
	for(i in II){
		W1 = W1 + W[[i]]
	}
	W1 = W1/length(II)
}


W1 = log(W1+1)

colnames(W1)[colnames(W1)=="EUR"] = "EMU"
rownames(W1)[rownames(W1)=="EUR"] = "EMU"


##### nodes & net #####


nodes = data.frame(colnames(W1))
colnames(nodes) = "id"
links = data.frame(NA,NA,NA)
colnames(links) = c('from','to','weight')
iter = 0
for(i in 1:dim(W1)[1]){for(j in 1:dim(W1)[1]){
	
	if( i< j && W1[i,j]>0 && W1[i,j] > 0.005*max(W1)){
		iter = iter + 1
		links[iter,] = c(rownames(W1)[i], colnames(W1)[j], W1[i,j]*20)
	}
	
}}

net =  graph_from_data_frame(d=links, vertices=nodes, directed=F) # 

E(net)$width <- E(net)$weight

V(net)$size = 16
#V(net)$size = NA
for(i in 1:dim(W1)[1]){
#	V(net)$size[i] <- sum(W1[i,])*20
	if(sum(colnames(W1)[i]==c("USA","EMU","GBR","JPN"))){V(net)$core[i] <- T}else{V(net)$core[i] <- F}
}

##### GRAPH #####

namePdf = paste("~/networkGraphStyle",style,"_",date,"SET1_lowerTh.pdf", sep='')

if(pdf){pdf(namePdf)}

if(style==1){
	plot(net, vertex.color=V(net)$col,  layout =layout_with_lgl)
}else if(style==2){
	cfg <- cluster_fast_greedy(as.undirected(net))
	V(net)$col = c( "skyblue", "red",  "green", "purple")[cfg$membership]
	plot(net, vertex.color=V(net)$col,  layout =layout_with_lgl)
}else if(style==3){
	cfg <- cluster_fast_greedy(as.undirected(net))
	plot(cfg, as.undirected(net), layout = layout_with_fr(net))
}else if(style==4){
	cfg <- cluster_fast_greedy(as.undirected(net))
	plot(cfg, as.undirected(net), layout = layout_with_lgl)
}else if(style==5){
	plot(net, layout = layout_in_circle)
}

if(pdf){dev.off()}



stop()

ceb <- cluster_edge_betweenness(net) 
plot(ceb,net)

plot(net, layout = layout_in_circle)

l <- layout_on_sphere(net)
l = layout_with_fr(net)
l <- layout_with_kk(net)
plot(net, layout =l)

plot(net, layout =layout_with_lgl)
plot(net, layout =layout_with_graphopt)

# Community detection based on greedy optimization of modularity
cfg <- cluster_fast_greedy(as.undirected(net))
plot(cfg, as.undirected(net), layout = layout_with_fr(net))




net <- graph_from_incidence_matrix(wnet)
net2 = bipartite.projection(net)$proj1
plot(net2)


plot(net, vertex.label.color="black", vertex.label.dist=1,
	vertex.size=7)

l <- layout_with_fr(net)
plot(net, layout=l)

#igraphOb <- graph_from_adjacency_matrix(W1)

#nn = graph_from_incidence_matrix(q)


##############################################################



g1 <- graph( edges=c("a",2, 2,3, 3,"a", 4,"a"),  directed=F ) 
g <- graph_from_literal("a"-2, 2-3, 3-"a", 4-"a")
E(g)$type = "countries" 
E(g)$weight = c(1,2,3,4)
V(g)$core = c(T, F, F, F)


plot(g)


plot(g, edge.arrow.size=.5, vertex.label.color="black", vertex.label.dist=1.5,
	vertex.color=c( "pink", "skyblue")[1+(V(g)$core)] )
	
	
# layout = layout_in_circle

edge_attr(g)
vertex_attr(g)

################################################################
nodes1 <- read.csv("Dataset1-Media-Example-NODES.csv", header=T, as.is=T)
links1 <- read.csv("Dataset1-Media-Example-EDGES.csv", header=T, as.is=T)


nodes <- read.csv("Dataset2-Media-User-Example-NODES.csv", header=T, as.is=T)
links <- read.csv("Dataset2-Media-User-Example-EDGES.csv", header=T, row.names=1)
net <- graph_from_data_frame(d=links, vertices=nodes, directed=F) 



