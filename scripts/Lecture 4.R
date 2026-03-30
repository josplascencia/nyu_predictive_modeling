library(ggplot2)
library(dplyr)
library(qcc)
################################
# Plot the data
################################

# calculate % n shows
noshows$NoShowPercetage <- noshows$No_Shows /  noshows$Number_apointments *100

noshows %>% ggplot(aes(x=Date, y=NoShowPercetage)) +
  geom_line(col="red") + ylim(0,80) + 
  ylab("No shows (%)") + 
  xlab("Date") + 
  geom_vline(xintercept=as.Date("2025-05-21") , lty=2, col="blue")

################################
# SPC chart
################################

# build SPC chart of pre intervention period
qcc(data = noshows$No_Shows[1:22] ,
    sizes = noshows$Number_apointments[1:22],
    type="p")

# build SPC chart of pre intervention period
qcc(data = noshows$No_Shows[1:22] ,
    sizes = noshows$Number_apointments[1:22],
    newdata = noshows$No_Shows[23:52] ,
    newsizes = noshows$Number_apointments[23:52],
    type="p")

#modify above graph by excluding any points that might be an artificat of the data
# collection process rather than genuine 


################################################################################
# Exercise: Influenza Best Practice Alert (BPA)
# Suggest you use the qcc library and a xbar.one chart
################################################################################

library(qcc)
library(dplyr)

# Calculate firings per patient 
Influenza_alert$firePerPatient <- Influenza_alert$fireings / Influenza_alert$patients

# obtain "xbar.one" chart for firePerPatient,i.e. use type = "xbar.one"
# you dont need the sizes paramiter  

qccOut <- qcc(...)

# sometimes process have problems with early data collection. Is this the case here? 

# obtain SPC chart for observations 20 to 131
# calculate main outcome fire Per Patient

# Lets look at the 
# are there any special causes in the pre intervention period?
# if so, use SPC with caution!

# Intervention 1: 2019-01-10 to 2019-02-13 (compare to 2018-09-01 to 2019-01-09) 
# Note: Pre intervention is observations 20:131
#       Post observations is 132:163

qccOut <- qcc(...)

#################################################
# optional - how to plot using ggplot
#################################################
# plot data using ggplot
# reform  data for ggplot
# assume you have saved result of qcc as qccOut
alertDaysPlot <- Influenza_alert[20:163,]
alertDaysPlot$type="As expected"
run <- alertDaysPlot[unlist(qccOut$violations[2]), ]
run$type <- "Run violation"
outlimits <- alertDaysPlot[unlist(qccOut$violations[1]), ]
outlimits$type <- "Out of control limits"
alertDaysPlot <- bind_rows(alertDaysPlot,outlimits, run   )
library(ggplot2)
ggplot(alertDaysPlot, aes(x=date, y=firePerPatient, colour=type)) +  geom_point() + scale_color_manual(values=c("#999999", "red", "orange")) +
  geom_hline( yintercept=qccOut$center, linetype="dotted") +
  geom_hline( yintercept=qccOut$limits[1], linetype="dotted") +
  geom_hline( yintercept=qccOut$limits[2], linetype="dotted") + ylim(0,20) + xlab("Date") + ylab("Fireings per patient") + scale_x_date(date_labels = "%Y %b") +
  geom_vline( xintercept=alertDaysPlot$date[132], linetype="dotted")
#################################################
# end optional - how to plot using ggplot
#################################################

# Intervention 2: 2019-09-01 to 2020-01-31 (compare to 2019-01-10 to 2019-02-13)
# To do! 
# update this analysis to use Intervention 2: 2019-09-01 to 2020-01-31 (compare to 2019-01-10 to 2019-02-13)


################################################################################
# Exercise 2: Colon Pathway Project
# Use xbar.one SPC to see if there was an change in cost in the intervention 
# but not the control group 
################################################################################

# see how many people are in the  in treat and control groups and in the pre and prost group

# to do 
#  Make a summary table of mean cost by month for the treated  group 
# pathwayCost$treated  - intervention or Comparator 
# pathwayCost$postInt  - pre / post 

# apply spc to the intervention group 
treatedMonthSummary <- pathwayCost %>% 
  filter(treated==1) %>% 
  group_by(YearMonth) %>% 
  summarise(meanCost= mean(costs)) %>% ungroup
# use the x bar one qcc
qcc( data=treatedMonthSummary$meanCost[1:24],
     newdata=treatedMonthSummary$meanCost[25:42],
     type="xbar.one")

# To do
# Now modify for comparitor group 



################################################################################
# Exercise 3: Colon Pathway Project
# Use xbar SPC to see if there was an change in cost in the intervention 
# but not the control group 
################################################################################



# How dose this differ for the xbar.one

compGroup <- pathwayCost %>% filter(treated==1)
compGroupGroupTranformed = 	qcc.groups(compGroup$costs, compGroup$YearMonth )
xbar.cost = qcc(data=compGroupGroupTranformed[1:24,],
                newdata=compGroupGroupTranformed[25:42,],
                type="xbar")
S.cost = qcc(data=compGroupGroupTranformed[1:24,],
             newdata=compGroupGroupTranformed[25:42,],
             type="S")

# To do
# Now modify for intervention group 

