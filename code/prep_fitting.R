# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# CHANGE THIS WITH THE PATH WHERE YOU SAVE ALL THE SCRIPTS AND THE DATA
pathToFolder <- codedir

# DATA FILE NAME
#mydata <- "/choices_fixationsR_odd.csv"

# load example data of a binary food choice task
main_folder <- file.path(pathToFolder)

## Clean data

# Keep only hidden or visible observations ! ! !
data <- cfr_odd

# Rename variables to match the list below
data <- data %>%
  rename(choice = choice,
         leftval = avgWTP_left,
         rightval = avgWTP_right,
         rt = rt,
         fixnum = fix_num,
         fixdur = fix_dur,
         roi = location,
         trial = trial,
         subject = parcode)

# Only keep variables of interest
voi <- c('choice','leftval','rightval','rt','fixnum','fixdur','roi','hidden','trial','subject')
data <- data[voi]

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

#
# # # data variables: # # #
#
# choice  -> =1 if left food item chosen, =0 if right food item chosen
# leftval  -> value option on the left
# rightval -> value option on the right
# rt      -> reaction time in ms
# fixnum  -> fixation number
# fixdur  -> fixation duration in ms
# roi     -> region of interest of the fixation (1 if fixation to the left option, 2 to the right option)
# trial   -> trial number
# subject -> subject number


### prepare data
# subject numbers
subjs<- unique(data$subject)

# calculate total fixation duration, total fixation time to the left option and total fixation time to the right option
for( s in subjs){
  for (t in unique(data$trial[data$subject==s])){
    #index for all fixations in one trial
    ind=which(data$subject==s & data$trial==t)
    #index for left fixations in the trial
    indl=which(data$subject==s & data$trial==t & data$roi==1)
    #index for right fixations in the trial
    indr=which(data$subject==s & data$trial==t & data$roi==0)
    #total fixation duration
    data$totfix[data$subject==s & data$trial==t] = sum(data$fixdur[ind])
    #fixation time to the left option
    data$fixleft[data$subject==s & data$trial==t] = sum(data$fixdur[indl])
    #fixation time to the right option
    data$fixright[data$subject==s & data$trial==t] = sum(data$fixdur[indr])
  }
}

# discard all the fixations, keep the first one
data<-data[data$fixnum==1,]

#non decision time = rt - total fixation time
data$ndt <- (data$rt - data$totfix)/1000 # make it in seconds
data$ndt[data$ndt<0] <- 0.0001

#--------------------------------#--------------------------------

# RT is positive if left food item chosen, negative if right food item chosen
data$rtPN[data$choice==1]<- data$rt[data$choice==1]/1000 # make it in seconds
data$rtPN[data$choice==0]<- -data$rt[data$choice==0]/1000 # make it in seconds

idxP = as.numeric(ordered(data$subject)) #makes a sequentially numbered subj index

# scale the value of the options
v_left = (data$leftval)/5
v_right = (data$rightval)/5

# proportion of fixations to the left option (nb. fixright = 1-gazeL)
gazeL = data$fixleft/data$totfix

# rt to fit
y = data$rtPN

# number of trials
N = length(y)

# number of subjects
ns = length(unique(idxP))

# non-decision time
ndt = data$ndt

# hidden trial indicator (as numeric makes it 2,1... convert to 1,0)
hidden = as.numeric(data$hidden)-1

# data
dat <- dump.format(list(N=N, y=y, idxP=idxP, v_left=v_left,v_right=v_right, gazeL=gazeL, ns=ns, ndt=ndt, hidden=hidden))

# Set the seed before setting random starting values and running the sampling algorithm
set.seed(seed)
print(paste0("seed: ", seed))

# create random values for the inital values of noise mean and variance
sig.mu1 = as.vector(matrix(1.3 + rnorm(1)*0.2,1,1))
sig.mu2 = as.vector(matrix(1.3 + rnorm(1)*0.2,1,1))
sig.mu3 = as.vector(matrix(1.3 + rnorm(1)*0.2,1,1))
sig.si1 = as.vector(matrix(runif(1)*10, 1,1))
sig.si2 = as.vector(matrix(runif(1)*10, 1,1))
sig.si3 = as.vector(matrix(runif(1)*10, 1,1))