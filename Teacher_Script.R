

############################# BIENVENUE #############################

############# I SOLEMNLY SWEAR THAT I AM UP TO NO GOOD ##############

## Loading packages

library(lavaan)
library(MASS)
library(metafor)
library(qgraph)

#############
## Data reported by Wang et al. (2026)

lower <- "

1.00																													
.611	1.00																												
.643	.581	1.00																											
.661	.658	.703	1.00																										
.651	.494	.643	.644	1.00																									
.653	.498	.492	.486	.488	1.00																								
.405	.655	.375	.464	.327	.564	1.00																							
.429	.416	.612	.505	.437	.613	.516	1.00																						
.520	.547	.573	.694	.525	.646	.674	.720	1.00																					
.480	.400	.476	.495	.617	.665	.472	.595	.686	1.00																				
.567	.412	.434	.433	.470	.746	.505	.473	.546	.574	1.00																			
.307	.579	.283	.400	.285	.444	.755	.369	.527	.361	.590	1.00																		
.365	.358	.515	.423	.375	.513	.475	.684	.574	.458	.626	.512	1.00																	
.406	.472	.441	.588	.421	.520	.594	.543	.761	.543	.641	.672	.694	1.00																
.450	.372	.401	.427	.597	.596	.442	.465	.544	.721	.704	.486	.565	.597	1.00															
.404	.356	.508	.419	.378	.376	.276	.368	.359	.377	.333	.247	.335	.369	.314	1.00														
.339	.303	.427	.323	.360	.301	.203	.305	.278	.320	.264	.142	.265	.241	.277	.718	1.00													
.366	.343	.477	.406	.386	.345	.296	.395	.359	.394	.320	.251	.360	.372	.334	.807	.756	1.00												
.378	.366	.465	.403	.333	.389	.337	.378	.352	.377	.332	.257	.348	.349	.301	.814	.656	.750	1.00											
.355	.326	.410	.347	.357	.326	.295	.299	.307	.376	.284	.219	.244	.294	.317	.743	.598	.684	.718	1.00										
.250	.267	.306	.274	.179	.330	.426	.406	.410	.318	.272	.277	.324	.361	.263	.453	.330	.436	.437	.380	1.00									
.229	.219	.288	.215	.182	.295	.310	.350	.336	.314	.241	.181	.269	.263	.257	.359	.335	.379	.371	.298	.803	1.00								
.216	.248	.294	.229	.177	.263	.355	.365	.338	.276	.205	.229	.286	.305	.235	.421	.336	.443	.419	.348	.845	.825	1.00							
.235	.281	.324	.272	.179	.329	.435	.383	.413	.307	.263	.283	.320	.344	.274	.428	.324	.393	.465	.378	.878	.759	.832	1.00						
.252	.226	.285	.260	.187	.340	.395	.405	.416	.326	.244	.223	.297	.309	.262	.344	.268	.356	.353	.372	.766	.708	.763	.807	1.00					
.213	.259	.290	.244	.160	.295	.339	.248	.290	.234	.335	.300	.352	.353	.238	.414	.286	.365	.403	.272	.535	.461	.478	.520	.422	1.00				
.205	.202	.251	.226	.171	.241	.299	.196	.257	.224	.284	.253	.281	.311	.231	.322	.282	.297	.338	.239	.438	.413	.411	.433	.365	.791	1.00			
.171	.185	.224	.227	.134	.225	.274	.196	.259	.180	.238	.236	.284	.299	.185	.340	.249	.309	.334	.250	.455	.387	.436	.457	.398	.830	.815	1.00		
.239	.247	.314	.304	.205	.297	.322	.270	.345	.272	.324	.289	.338	.364	.268	.416	.302	.393	.442	.315	.526	.457	.460	.549	.439	.858	.712	.805	1.00	
.218	.204	.260	.220	.185	.280	.306	.248	.270	.271	.289	.269	.302	.284	.251	.357	.256	.342	.387	.322	.436	.395	.413	.441	.424	.725	.667	.721	.762	1.00
"

n <- 423
rm <- lav_getcov(lower, lower=T, diagonal = T) ## from half to full matrix of correlations

dfall <- data.frame(mvrnorm(n=n,mu=rep(0,30),Sigma=rm,empirical=T)) ## simulated data set

df1 <- dfall[,c(1:5,16:20)] ## time 1
df2 <- dfall[,c(6:10,21:25)] ## time 2
df3 <- dfall[,c(11:15,26:30)] ## time 3

names(df1) <- names(df2) <- names(df3) <- ## naming the variables
  
  c("EO","ER","CO","TP","OM",
    "EC","CG","PS","SP","EP")

#######################
## The MultiNet function
## taking two data sets,
## a vector of names (optional),
## a vector of colors,
## and a vector of letter locations (optional) as input

MultiNet <- function(data1,data2,namevec=names(data1),colvec,legvec=rep("topleft",4),panels=4,add=F){
  
  datadiff <- data2-data1 ## difference scores
  
  datamat1 <- datamat2 <- datamat3 <- datamat4 <- datamat5 <- vector() ## to be filled below
  
  for(x in 1:ncol(data1)){ ## looping through all variables as x
    
    datarow1 <- datarow2 <- datarow3 <- datarow4 <- datarow5 <- vector() ## to be filled below
    
    for(d in 1:ncol(datadiff)){ ## looping through difference scores
      
      if(x==d){ ## if outcome = x
        eff1 <- eff2 <- eff3 <- eff4 <- 0
        i2 <- NA}
      
      if(x!=d){ ## if outcome not equal to x
        
        fit1 <- lm(datadiff[,d] ~ data1[,x]+data1[,d]) ## model 1
        fit2 <- lm(datadiff[,d] ~ data1[,x]+data2[,d]) ## model 2
        fit3 <- lm(datadiff[,d] ~ data1[,x]) ## model 3
        
        pv1 <- summary(fit1)$coefficients[2,4] ## p-value 1
        pv2 <- summary(fit2)$coefficients[2,4] ## p-value 2
        pv3 <- summary(fit3)$coefficients[2,4] ## p-value 3
        
        eff1.temp <- fit1$coefficients[2] ## effect 1
        eff2.temp <- fit2$coefficients[2] ## effect 2
        eff3.temp <- fit3$coefficients[2] ## effect 3
        
        se1 <- summary(fit1)$coefficients[2,2] ## se 1
        se2 <- summary(fit2)$coefficients[2,2] ## se 2
        se3 <- summary(fit3)$coefficients[2,2] ## se 3
        
        ball <- c(eff1.temp,eff2.temp,eff3.temp) ## all effects
        seall <- c(se1,se2,se3) ## all standard errors
        
        b.fish <- 0.5*log((1+ball)/(1-ball)) ## Fisher's transformation of effects
        se.fish <- 0.5*log((1+seall)/(1-seall)) ## Fisher's transformation of SE
        
        ###### Following Bartos et al.
        
        w <- 1/3 ## equal weight to the three effects
        random1 <- rma(yi=b.fish, vi=se.fish^2)
        res <- rma(yi=b.fish, vi=(se.fish^2)/w, tau=random1$tau2)
        
        ######
        
        pv4 <- res$pval ## p-value for meta-effect
        pred <- predict(res, transf=transf.ztor) ## transforms back from Fisher's
        eff4.temp <- pred$pred ## meta-effect
        
        i2 <- round(res$I2,4) ### a measure of heterogeneity 
        
        ## printing the meta-effect if it is significant
        
        if(pv4<0.05) print(paste("x=",namevec[x],"; y=",namevec[d],
                                 "; b=",round(eff4.temp,3),"; low=",round(pred$ci.lb,3),
                                 "; upp=",round(pred$ci.ub,3),"; p=",round(pv4,4), sep=""))
        
        #############
        
        eff1 <- ifelse(pv1<0.05,eff1.temp,0) ## rounding, effect 1
        eff2 <- ifelse(pv2<0.05,eff2.temp,0) ## rounding, effect 2
        eff3 <- ifelse(pv3<0.05,eff3.temp,0) ## rounding, effect 3
        eff4 <- ifelse(pv4<0.05,eff4.temp,0) ## rounding, effect 4
      }
      
      datarow1 <- c(datarow1,eff1) ## adding effect 1 to a vector
      datarow2 <- c(datarow2,eff2) ## adding effect 2 to a vector
      datarow3 <- c(datarow3,eff3) ## adding effect 3 to a vector
      datarow4 <- c(datarow4,eff4) ## adding effect 4 to a vector
      
      datarow5 <- c(datarow5,i2) ## heterogeneity
    }
    
    datamat1 <- rbind(datamat1,datarow1) ## adding vector to a matrix
    datamat2 <- rbind(datamat2,datarow2) ## adding vector to a matrix
    datamat3 <- rbind(datamat3,datarow3) ## adding vector to a matrix
    datamat4 <- rbind(datamat4,datarow4) ## adding vector to a matrix
    
    datamat5 <- rbind(datamat5,datarow5) ## heterogeneity
  }
  
  ## naming rows and columns in the matrices
  
  row.names(datamat1) <- row.names(datamat2) <-
    row.names(datamat3) <- row.names(datamat4) <-
    row.names(datamat5) <-  
    colnames(datamat1) <- colnames(datamat2) <-
    colnames(datamat3) <- colnames(datamat4) <- 
    colnames(datamat5) <- namevec
  
  datalist.tot <- list(datamat1,datamat2,datamat3,datamat4,datamat5)
  datalist <- list(datamat1,datamat2,datamat3,datamat4) ## list with all matrices
  
  mx <- max(unlist(lapply(datalist,function(m) max(abs(m))))) ## the strongest effect
  
  if(add==F) par(mar=c(0,0,0,0), oma=c(1,1,1,1), mfrow=c(panels/2,2)) ## setting margins and layout
  pl <- ifelse(add==F,1,5)
  
  for(mod in 1:4){ ## the four panels in the figure
    
    ## printing the network graph
    
    qgraph(datalist[[mod]], labels=namevec, asize=6, theme="colorblind", maximum=mx,
           palette="colorblind", legend=F, color=colvec, 
           node.width=1.5, edge.width=2, edge.labels=F, diag=F)
    
    legend(legvec[mod], title=LETTERS[pl], legend="", bty="n", cex=1.5) ## panel letter
    
    box(,col="gray") ## box around plot
    pl <- pl+1
    
  }
  
  return(datalist.tot) ## the function returns the five matrices
}

#######################
## Applying MultiNet  on data
## simulating the data used by Shi et al.

colvec <- c(rep("skyblue",5),rep("orange",5))
legvec <- c("topleft","topleft","topleft","topleft")

res1 <- MultiNet(data1=df1,data2=df2,colvec=colvec, legvec=legvec, panels=8) ## applying MultiNet
res2 <- MultiNet(data1=df2,data2=df3,colvec=colvec, legvec=legvec, add=T) ## applying MultiNet

res1 ## a look at the matrices
res2

########################## MISCHIEF MANAGED #########################

############################# AU REVOIR #############################


