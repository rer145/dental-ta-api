#* @apiTitle TADA API
#* @apiDescription This is the analysis API for TADA, created by Dr. Nicolas Herrmann
#* @apiContact list(name = "Ron Richardson", email = "ron.richardson@gmail.com")
#* @apiVersion 1.0.0

#* @filter cors
cors <- function(req, res) {
    res$setHeader("Access-Control-Allow-Origin", "*")
    plumber::forward()
}

#* Simple echo
#* @preempt cors
#* @param msg The message to echo
#* @get /echo
function (res, msg = "") {
    res$setHeader("Access-Control-Allow-Origin", "*")
    list(
        msg1 = paste0("The message is: '", msg, "'")
    )
}


#* test
#* @preempt cors
#* @serializer unboxedJSON
#* @get /test
function (res) {
    res$setHeader("Access-Control-Allow-Origin", "*")
    load("TADA.RData")

    results <- list(
        scores = tooth.scores
    )

    results
}

#* TADA
#* @preempt cors
#* @serializer unboxedJSON
#* @param dc dc
#* @param dm1 dm1
#* @param dm2 dm2
#* @param UI1 UI1
#* @param UI2 UI2
#* @param LI1 LI1
#* @param LI2 LI2
#* @param C C
#* @param P3 P3
#* @param P4 P4
#* @param M1 M1
#* @param M2 M2
#* @param M3 M3
#* @get /tada
function (res, 
    dc = NA, dm1 = NA, dm2 = NA, UI1 = NA, UI2 = NA, LI1 = NA, LI2 = NA, C = NA,
    P3 = NA, P4 = NA, M1 = NA, M2 = NA, M3 = NA) {

    time.start.all <- Sys.time()

    res$setHeader("Access-Control-Allow-Origin", "*")

    tryCatch({ 
        time.end.all <- Sys.time()

        inputs_header <- c('ID', 'dc', 'dm1', 'dm2', 'UI1', 'UI2', 'LI1', 'LI2',
            'C', 'P3', 'P4', 'M1', 'M2', 'M3', 'Neander', 'Obs')

        print('inputs')
        print('----------------------')
        print(paste('dc=', dc))
        print(paste('dm1=', dm1))
        print(paste('dm2=', dm2))
        print(paste('UI1=', UI1))
        print(paste('UI2=', UI2))
        print(paste('LI1=', LI1))
        print(paste('LI2=', LI2))
        print(paste('C=', C))
        print(paste('P3=', P3))
        print(paste('P4=', P4))
        print(paste('M1=', M1))
        print(paste('M2=', M2))
        print(paste('M3=', M3))
        print('----------------------')

        inputs <- data.frame(
            1,
            as.numeric(dc),
            as.numeric(dm1),
            as.numeric(dm2),
            as.numeric(UI1),
            as.numeric(UI2),
            as.numeric(LI1),
            as.numeric(LI2),
            as.numeric(C),
            as.numeric(P3),
            as.numeric(P4),
            as.numeric(M1),
            as.numeric(M2),
            as.numeric(M3),
            FALSE,
            1,
            stringsAsFactors = TRUE)
        names(inputs) <- inputs_header
        print(inputs)

        print("GENERATING RESULTS")

        analysis_results <- do.get.age(inputs)
        plot_results <- do.plot.teeth(inputs)

        results <- list(
            inputs = inputs
            , outputs = list(
                mean_corrected_age = analysis_results[["mu"]]
                , within_variance = analysis_results[["within"]]
                , between_variance = analysis_results[["between"]]
                , known_age = analysis_results[["p.seq"]]
                , known_age_lower_95 = analysis_results[["lo"]]
                , known_age_upper_95 = analysis_results[["hi"]]
            )
            , images = list(
                distribution = analysis_results[["distribution"]]
                , formation = plot_results[["formation"]]
            )
            
        )

        results

    }, error = function(ex) { 
        print("ERROR IN ANALYSIS")
        print(ex$message)
        print(ex)
        return(NULL)
    })
}

convert_plot_to_base64 <- function (plot) {
    fn<-tempfile(fileext='.png')
    # fn <- "/tmp/image.png"
    # fn <- paste("./plot_", generate_random_string(10), ".png", sep="")
    png(fn)
    print(plot)
    dev.off()
    return(base64enc::base64encode(fn))
}

generate_random_string <- function(length) {
  # Define the pool of characters to choose from
  char_pool <- c(LETTERS, letters, 0:9)

  # Sample 'length' characters from the pool with replacement
  random_chars <- sample(char_pool, size = length, replace = TRUE)

  # Collapse the sampled characters into a single string
  random_string <- paste(random_chars, collapse = "")

  return(random_string)
}

convert_time_display <- function(tEnd, tStart) {
    return(difftime(tEnd, tStart, units="secs")[[1]])
}

tryGetValue <- function(value) {
    tryCatch(
        { return(value) }
        , error = { return(NA) }
        , warning = { return(NULL) }
    )
}

now_utc <- function() {
    now <- Sys.time()
    attr(now, "tzone") <- "UTC"
    format(lubridate::as_datetime(now), "%Y-%m-%dT%H:%M:%SZ")
}



do.get.age <- function (current_inputs, id=1,lo=0.75,hi=25.75,left=0,right=25,def.int=0.1,
                  put.points=F,put.L=0,put.R=20,drop=NA,retain=NA,Known.age=NA,
                  teeths=rep(NA,13),lab=NA,anote='')
{
    print('running do.get.age')
    print('---------------------------------')

    load("TADA.RData")

    # print('existing tooth.scores')
    # print(tooth.scores)

    tooth.scores <- current_inputs

    # print('new tooth.scores')
    # print(tooth.scores)

    
    # MFH <- read.csv('MFH_2025.csv')
    # MFH2 <- read.csv('MFH_2025.csv')
    # MUS <- read.csv('MUS_2025.csv')

    ##################################################################
    tooths <-function(tt,teeth,integ)
    {
        # j is the index for tooth (1:13)
        # i is the score for the given tooth (2:17, as cusp initiation
        # cannot be scored in paleoanth)
        
        # tt=log10(tt+0.75)
        cum=0
        for(j in 1:13){
            i=teeth[j]
            if(!is.na(i)){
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
                    sto=max(pnorm(tt,mu1,.042*log(10))-pnorm(tt,mu2,.042*log(10)),1.e-200)
                    cum=cum+log(sto)
                    
                }
                else{
                    mu1=MFH2[i,j]
                    mu2=MFH2[i+1,j]
                    while(mu1==mu2)
                    {
                        i=i+1
                        mu2=MFH2[i,j]
                    }
                    sto=max(pnorm(tt,mu1,.042*log(10))-pnorm(tt,mu2,.042*log(10)),1.e-200)
                    cum=cum+log(sto)
                }
            }
        }
        return(exp(cum)/integ)
    }
    ##################################################################
    tooths2 <-function(tt,teeth,integ,mu)
    {
        # j is the index for tooth (1:13)
        # i is the score for the given tooth (2:17, as cusp initiation
        # cannot be scored in paleoanth)
        
        # tt=log10(tt+0.75)
        cum=0
        for(j in 1:13){
            i=teeth[j]
            if(!is.na(i)){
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
                    sto=max(pnorm(tt,mu1,.042*log(10))-pnorm(tt,mu2,.042*log(10)),1.e-200)
                    cum=cum+log(sto)
                    
                }
                else{
                    mu1=MFH2[i,j]
                    mu2=MFH2[i+1,j]
                    while(mu1==mu2)
                    {
                        i=i+1
                        mu2=MFH2[i,j]
                    }
                    sto=max(pnorm(tt,mu1,.042*log(10))-pnorm(tt,mu2,.042*log(10)),1.e-200)
                    cum=cum+log(sto)
                }
            }
        }
        return(exp(cum)/integ*(tt-mu)^2)
    }
    ##################################################################
    tooths3 <-function(mu,i.tooth)
    {
        # print(paste('i.tooth=', i.tooth))
        # print(paste('MFH2 = ', MFH2[,i.tooth]))
        mu.tran=c(-Inf,MFH2[,i.tooth])
        # print(paste('mu=', mu))
        # print(paste('mu.tran=', mu.tran))
        # 
        sto=pnorm(mu,mu.tran,.042*log(10),lower=F)
        toother=which.max(diff(sto))-1
        if(toother==0) toother=1
        return(toother)
    }
    ##################################################################
    if(!is.na(id)) teeth=as.numeric(tooth.scores[id,-1])
    else(teeth=teeths)
    if(nchar(anote)>0) anote=paste(', ',anote)
    print('Tooth scores before any potential dropped scores')
    print(teeth)
    
    
    m<-teeth
    m[is.na(m)]<-0
    print(m)
    
    if (m[1] > 0) {hi=3}
    else if (m[2] > 0) {hi=3}   
    else if (m[3] > 0) {hi=3}
    else hi=25.75
    
    if (m[1] > 3) {hi=5}                 # set to (m[1] > 1) {h=5} for the recalculated MFH2 and MUS matrices 
    else if (m[2] > 3) {hi=5}            # set to (m[2] > 1) {h=5} for the recalculated MFH2 and MUS matrices
    else if (m[3] > 3) {hi=5}            # set to (m[3] > 1) {h=5} for the recalculated MFH2 and MUS matrices
    else hi=hi
    
    if (m[1] > 8) {hi=15}
    else if (m[2] > 8) {hi=15}
    else if (m[3] > 8) {hi=15}
    else hi=hi
    
    if (m[1] > 0) {right=3}             # set to (m[1] > 0) {right=3} for the plots 
    else if (m[2] > 0) {right=3}        # set to (m[2] > 0) {right=3} for the plots 
    else if (m[3] > 0) {right=3}        # set to (m[3] > 0) {right=3} for the plots 
    else right=25
    
    if (m[1] > 3) {right=5}             # set to (m[1] > 3) {right=5} for the plots 
    else if (m[2] > 3) {right=5}        # set to (m[2] > 3) {right=5} for the plots 
    else if (m[3] > 3) {right=5}        # set to (m[3] > 3) {right=5} for the plots 
    else right=right
    
    if (m[1] > 8) {right=15}
    else if (m[2] > 8) {right=15}
    else if (m[3] > 8) {right=15}
    else right=right
    
    if (m[1] > 0) {left=-1}             # set to (m[1] > 0) {left=-1} for the plots
    else if (m[2] > 0) {left=-1}        # set to (m[2] > 0) {left=-1} for the plots
    else if (m[3] > 0) {left=-1}        # set to (m[3] > 0) {left=-1} for the plots
    else left=0
    
    if (m[1] > 3) {left=0}              # set to (m[1] > 3) {left=0} for the plots
    else if (m[2] > 3) {left=0}         # set to (m[1] > 3) {left=0} for the plots
    else if (m[3] > 3) {left=0}         # set to (m[1] > 3) {left=0} for the plots
    else left=left
    
    N.drop=length(drop)
    for(i in 1:N.drop) teeth[drop[i]]=NA
    if(!is.na(retain[1])){
        sto=rep(NA,13)
        N.retain=length(retain)
        for(i in 1:N.retain){
            sto[retain[i]]=teeth[retain[i]]
        }
        teeth=sto
    }

    denom=integrate(Vectorize(tooths,"tt"),lower=log(lo),upper=log(hi),teeth=teeth,integ=1.0)$val
    mu=optimize(tooths,lower=log(lo),upper=log(hi),maximum=T,teeth=teeth,integ=denom)$max
    mus=rep(NA,13)
    
    for(i in 1:13){
        if(!is.na(teeth[i])){
            mus[i]=MUS[teeth[i],i]
        }
    }
    between=var(mus,na.rm=T)
    
    within=integrate(Vectorize(tooths2,"tt"),lower=log(lo),upper=log(hi),teeth=teeth,integ=denom,mu=mu)$val
    age=log(seq(0,25,def.int)+0.75)
    N=NROW(age)
    prob=0
    for(i in 1:N) prob[i]=tooths(age[i],teeth,denom)
    top=max(prob)
    top=max(top,dnorm(mu,mu,sqrt(within)))

    fn <- tempfile(fileext = '.png')
    png(fn)

    if(!is.na(id)){
        plot(exp(age)-.75,prob,type='l',xlim=c(left,right),ylim=c(0,top),lwd=2,
             xlab='Age (years)',ylab='Density',main=paste(tooth.scores[id,1],anote),axes=F)}
    else
    {
        plot(exp(age)-.75,prob,type='l',xlim=c(left,right),ylim=c(0,top),lwd=2,
             xlab='Age (years)',ylab='Density',main=lab,axes=F)}
    
    box()
    axis(1)
    if(put.points==T){
        age=log(seq(put.L,put.R,.05)+0.75)
        points(exp(age)-.75,dnorm(age,mu,sqrt(within)),pch=19)
    }
    else {lines(exp(age)-.75,dnorm(age,mu,sqrt(within)),lwd=2,lty=2)}
    age=log(seq(0,25,def.int)+0.75)
    if(!is.na(between)) lines(exp(age)-.75,dnorm(age,mu,sqrt(within+between)),lwd=2,lty=2)
    if(!is.na(Known.age)) lines(rep(Known.age,2),c(0,1000),lwd=2)
    print(noquote(paste('Mean natural log conception-corrected age = ',mu)))
    abline(v=exp(mu)-0.75)
    text(exp(mu)-0.75,top-0.15,round(exp(mu)-0.75,3),pos=4,cex=0.75)
    abline(v=exp(mu-(1.96*(within+between)^0.5))-0.75,lty=2,col='red')
    if(is.na(between)) abline(v=exp(mu-(1.96*(2*within)^0.5))-0.75,lty=2,col='blue')
    text(exp(mu-(1.96*(within+between)^0.5))-0.75,top-0.5,round(exp(mu-(1.96*(within+between)^0.5))-0.75,3),pos=2,cex=0.75)
    if(is.na(between)) text(exp(mu-(1.96*(2*within)^0.5))-0.75,top-0.5,round(exp(mu-(1.96*(2*within)^0.5))-0.75,3),pos=2,cex=0.75)
    abline(v=exp(mu+(1.96*(within+between)^0.5))-0.75,lty=2,col='red')
    if(is.na(between)) abline(v=exp(mu+(1.96*(2*within)^0.5))-0.75,lty=2,col='blue')
    text(exp(mu+(1.96*(within+between)^0.5))-0.75,top-0.5,round(exp(mu+(1.96*(within+between)^0.5))-0.75,3),pos=4,cex=0.75)
    if(is.na(between)) text(exp(mu+(1.96*(2*within)^0.5))-0.75,top-0.5,round(exp(mu+(1.96*(2*within)^0.5))-0.75,3),pos=4,cex=0.75)
    
    dev.off()
    
    print(noquote(paste('Within-tooth variance  = ',within)))
    print(noquote(paste('Between-tooth variance = ',between)))
    print(noquote(paste('Lower limit of integration (straight scale) = ',lo)))
    print(noquote(paste('Upper limit of integration (straight scale) = ',hi)))
    if(!is.na(id)) (lab=as.vector(tooth.scores[id,1]))
    new.teeth=rep(NA,13)
    for(i in 1:13){
        if(!is.na(teeth[i])) new.teeth[i]=tooths3(mu,i)
    }
    
    
    
    if(!is.na(new.teeth[1]))
    {if(new.teeth[1]==8) new.teeth[1]=teeth[1]}
    for(i in 4:5){
        if(!is.na(new.teeth[i]))
        {if(new.teeth[i]<=8) new.teeth[i]=teeth[i]}}
    for(i in 6:7){
        if(!is.na(new.teeth[i]))
        {if(new.teeth[i]<=8) new.teeth[i]=teeth[i]}}
    for(i in 8:10){
        if(!is.na(new.teeth[i]))
        {if(new.teeth[i]==8) new.teeth[i]=teeth[i]}}
    obj=tooths(tt=mu,teeth=teeth,integ=1)
    nu=tooths(tt=mu,teeth=new.teeth,integ=1)
    print('Most likely scores given age (estimated after any potential drops)')
    print(new.teeth)
    print(obj)
    print(nu)

    for(i in 1:13){
        # MODIFIED!
        if(!is.na(new.teeth[i])) new.teeth[i]=tooths3(mu,i)
        # new.teeth[i]=tooths3(mu,i)
    }
    if(!is.na(new.teeth[1]))
    {if(new.teeth[1]==8) new.teeth[1]=teeth[1]}
    for(i in 4:5){
        if(!is.na(new.teeth[i]))
        {if(new.teeth[i]<=8) new.teeth[i]=teeth[i]}}
    for(i in 6:7){
        if(!is.na(new.teeth[i]))
        {if(new.teeth[i]<=8) new.teeth[i]=teeth[i]}}
    for(i in 8:10){
        if(!is.na(new.teeth[i]))
        {if(new.teeth[i]==8) new.teeth[i]=teeth[i]}}
    
    print(new.teeth)
    print(obj/nu)
    
    if(is.na(between)) return(list(lab=lab,mu=mu,within=within,between=between,p.seq=NA,lo=lo,hi=hi))
    return(list(
        lab=lab,
        mu=mu,
        within=within,
        between=between,
        p.seq=obj/nu,
        lo=lo,
        hi=hi,
        distribution = base64enc::base64encode(fn)
    ))
}

do.plot.teeth <- function (current_inputs,id=1,Known.L=-10,Known.R=-10,teeths=c(NA,15,14,NA,5,NA,NA,9,6,5,NA,NA,NA),
                         sto.lab='Expected Formation at Age 10')
{
    print('running do.plot.teeth')
    print('---------------------------------')

    # pdf(NULL)

    load("TADA.RData")
    tooth.scores <- current_inputs

    # MFH <- read.csv('MFH_2025.csv')
    # MFH2 <- read.csv('MFH_2025.csv')
    # MUS <- read.csv('MUS_2025.csv')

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

    fn <- tempfile(fileext = '.png')
    png(fn)


    if(!is.na(id)){
        result <- plot(c(0,1),c(0,1),type='n',xlim=c(-1,22),axes=F,
             xlab='Age',ylab='Density',ylim=c(0,13),
             main=paste(tooth.scores[id,1]))}
    else{
        result <- plot(c(0,1),c(0,1),type='n',xlim=c(-1,22),axes=F,
              xlab='Age',ylab='Density',ylim=c(0,13),main=sto.lab)
    }
    box()
    axis(1)
    for(i in 0:12) abline(i,0)
    lines(c(0,0),c(-1,14))
    lines(c(20,20),c(-1,14))
    if(Known.L!=-10) lines(rep(Known.L,2),c(-1,14))
    if(Known.R!=-10) lines(rep(Known.R,2),c(-1,14))
    if(is.na(id)) teeth=teeths
    else {teeth=tooth.scores[id,-1]}
    # print(teeth)
    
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
        if(!is.na(j)) text(20.2,13-i+.5,tooth.scores[j],adj=c(0,.5))
    }

    dev.off()

    return(
        list(
            formation = base64enc::base64encode(fn)
        )
    )
}


# obj=structure(c(0.164645682728558, 0.899805458667659, 0.476377944956582,
# 0.702186459070747, 0.610830839190904, 0.441056898489228, 0.438759998183299,
# 0.438759998183299, 0.592678016549752, 0.784797440327601, 0.311055525598271,
# 0.645424255087385, 0.574002865155155, 1.04264536703987, 0.951037367800852,
# 0.603251011876375, 1.05263157894737, 0.106983302325428, 0.106983302325428,
# 0.950477424479285, 0.303930832342928, 0.560578693935637, 0.600937181772089,
# 0.118275522304579, 0.271496947011247, 0.549736107208176, 0.552765483523776,
# 0.296632903223354, 0.515656432319588, 0.501210545113548, 1.05260484251372,
# 0.951478237481924, 0.706173350611486, 1.05263157894737, 0.121513242605929,
# 0.955713841062925, 0.360691203578481, 0.720388706753091, 0.659203428691458,
# 0.566524120990583, 0.126864391815836, 0.686893327179715, 0.453655450510473,
# 0.529314877750986, 0.208514199691008, 0.520212555293192, 0.624091652828244,
# 1.05182888104397, 0.861474807272684, 0.677769827799991, 1.05263157894737,
# 1.05263157894737, 1.05263157894737, 1.05263157894737, 1.05263157894737,
# 1.05263157894737, 0.640949634036484, 0.640949634036484, 0.640949634036484,
# 0.34515621246639, 0.536497524792233, 0.284444003994213, 1.052632,
# 1.052632, 1.05263157894737, 0, 0, 0, 1.05263157894737, 1.05263157894737,
# 1.05263157894737, 1.05263157894737, 1.05263157894737, 0.547995170044931,
# 0.547995170044931, 0.547995170044931, 0.323837464742566, 0.539359042893524,
# 0.363262574262047, 1.052632, 1.052632, 1.05263157894737, 0, 0,
# 0, 1.05263157894737, 1.05263157894737, 1.05263157894737, 1.05263157894737,
# 1.05263157894737, 1.05263157894737, 1.05263157894737, 1.05263157894737,
# 0.496177632957919, 0.628592287282343, 0.315006818240173, 0.395872077937051,
# 0.168002310435728, 1.052623, 0, 0, 0, 1.05263157894737, 1.05263157894737,
# 1.05263157894737, 1.05263157894737, 1.05263157894737, 1.05263157894737,
# 1.05263157894737, 1.05263157894737, 0.643035477268336, 0.527383460805062,
# 0.373134610440663, 0.273217331667863, 0.246040199683812, 1.052623,
# 0, 0, 0, 0.723082030657873, 0.904934157264072, 0.973149519047962,
# 0.897666339216396, 0.854486616674623, 0.583779895251521, 0.550672622840476,
# 0.550672622840476, 0.900943053328292, 0.601399885800024, 0.241290755594014,
# 0.490556538821616, 0.449353215443344, 1.052623, 0, 0, 0, 0.715046739332682,
# 0.691147727293633, 0.683061117454533, 0.64904440142063, 0.548978474863221,
# 0.484992191262669, 0.501334649869696, 0.501334649869696, 0.746711480302694,
# 0.510670698143865, 0.243929016894758, 0.480068145102355, 0.4093936349583,
# 1.052623, 0, 0, 0, 0.658918251102838, 0.589593596115461, 0.44087173454641,
# 0.455929609150581, 0.496069012419981, 0.377511075976835, 0.436271038558216,
# 0.436271038558216, 0.625791899557453, 0.506138346469598, 0.27898177553887,
# 0.40457976454355, 0.481444789432897, 1.052623, 0, 0, 0, 0, 0.970549505605535,
# 0.910910462052479, 0.797597605200458, 0.887786372704815, 0.660956320047176,
# 0.754672724997884, 0.848642228403703, 0.34221229526318, 0.240911816542405,
# 0.235001581059735, 0.526633297407221, 0.709698938256659, 1.052623,
# 0, 0, 0, 0.251198028106785, 0.558276260913264, 0.352708199899313,
# 0.388452077745746, 0.505876583055556, 0.414755559656101, 0.433252539962073,
# 0.559099730545655, 0.309387796192153, 0.279531173153755, 0.165341309821737,
# 0.32883415731014, 0.582388701799474, 1.052623, 0, 0, 0, 0.203702321573151,
# 0.225662301266584, 0.228997897145796, 0.190383895628813, 0.180139762050102,
# 0.211413462422148, 0.243085454368063, 0.329743744827291, 0.199788753008826,
# 0.17897268713259, 0.124560481010746, 0.271096232547244, 0.391110081204736,
# 1.052623, 0, 0, 0), dim = c(17L, 13L), dimnames = list(NULL,
#     c("col1", "col2", "col3", "col4", "col5", "col6", "col7",
#     "col8", "col9", "col10", "col11", "col12", "col13")))