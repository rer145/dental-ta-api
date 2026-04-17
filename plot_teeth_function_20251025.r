function (id=1,Known.L=-10,Known.R=-10,teeths=c(NA,15,14,NA,5,NA,NA,9,6,5,NA,NA,NA),
                         sto.lab='Expected Formation at Age 10')
{
    ##################################################################
    tooths <-function(tt,j = 1, i = 2)
    {
        ##j is the index for tooth (1:13)
        ## i is the score for the given tooth (2:17, as cusp initiation
        ## cannot be scored in paleoanth)
        if(j==4 | j==5){
            if(i>=12){
                mu1=MFH2[12,j]
                mu2=Inf
            }
            else{
                mu1=MFH2[i,j]
                mu2=MFH2[i+1,j]
                while(mu1==mu2)
                {
                    i=i+1
                    mu2=MFH2[i,j]
                }
            }
            return(pnorm(tt,mu1,.042*log(10))-pnorm(tt,mu2,.042*log(10)))
            
        }
        else{
            mu1=MFH2[i,j]
            mu2=MFH2[i+1,j]
            while(mu1==mu2)
            {
                i=i+1
                mu2=MFH2[i,j]
            }
            return(pnorm(tt,mu1,.042*log(10))-pnorm(tt,mu2,.042*log(10)))
        }
    }
    ##################################################################
    if(!is.na(id)){
        plot(c(0,1),c(0,1),type='n',xlim=c(-1,22),axes=F,
             xlab='Age',ylab='Density',ylim=c(0,13),
             main=paste(tooth.scores[id,1]))}
    else{plot(c(0,1),c(0,1),type='n',xlim=c(-1,22),axes=F,
              xlab='Age',ylab='Density',ylim=c(0,13),main=sto.lab)}
    box()
    axis(1)
    for(i in 0:12) abline(i,0)
    lines(c(0,0),c(-1,14))
    lines(c(20,20),c(-1,14))
    if(Known.L!=-10) lines(rep(Known.L,2),c(-1,14))
    if(Known.R!=-10) lines(rep(Known.R,2),c(-1,14))
    if(is.na(id)) teeth=teeths
    else {teeth=tooth.scores[id,-1]}
    print(teeth)
    
    test.uni=c(1,4:10)
    for(i in 1:8){
        test.it=teeth[test.uni[i]]
        if(!is.na(test.it)){
            if(test.it==8) return(' No root clefts for uniradicular tooth')
        }
    }
    
    logage=seq(log(.75),log(20.75),.01)
    
    for(j in 1:13){
        if(!is.na(teeth[j])){
            
            
            polygon(c(0,exp(logage)-.75,20,0),
                    c(13-j,tooths(logage,j=j,i=as.numeric(teeth[j]))/obj[as.numeric(teeth[j]),j]+13-j,13-j,13-j),density=40)
        }
    }
    
    teeth.lab=c('c','m1','m2','UI1','UI2','LI1','LI2','C','P3','P4','M1','M2','M3')
    for(i in 1:13) text(-.9,13-i+.5,teeth.lab[i])
    for(i in 1:13){
        j=as.numeric(teeth[i])
        if(!is.na(j)) text(20.2,13-i+.5,scores[j],adj=c(0,.5))
    }
}
