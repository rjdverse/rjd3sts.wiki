### Introduction 

The state space framework allows to deal with mixed frequency information.

When working with mixed frequencies in state space, a "cumulator" variable is usually defined to bring together the high frequency input and the low frequency input in a single time series. More details can be found for example in *Proietti (2005): Temporal Disaggregation by State Space Methods: Dynamic Regression Methods Revisited*.

#### Seasonal adjustment of series that have changed frequency

```{r}
library(rjd3toolkit)
library(rjd3sts)

# input

## series
s<-rjd3toolkit::Retail$BookStores
sm<-window(s, end=c(2005,12))
sq<-rjd3toolkit::aggregate(window(s, start=c(2006,1)), nfreq=4, conversion = "Sum")

## cumulated series (by quarter)
df<-data.frame(nrow=length(s), ncol=4)
df[(1:length(sm)),1]<-sm
df[seq(length(sm)+3,length(s),3),1]<-sq
df[is.na(df[,1]),1]<-0
df[,2]<-time(s)
df[,3]<-ifelse(df[,2] %% 1 < .25, paste0(floor(df[,2]),"Q1"),
          ifelse(df[,2] %% 1 < .5, paste0(floor(df[,2]),"Q2"),
             ifelse(df[,2] %% 1 < .75, paste0(floor(df[,2]),"Q3"),paste0(floor(df[,2]),"Q4"))))
df[,4]<-ave(df[,1], df[,3], FUN = cumsum)
df[which(df[,1] == 0),4]<-NA
sc<-ts(df[,4], start=start(s), frequency=12)

## some calendar regressors
x_calendar<-rjd3toolkit::national_calendar(list(
  rjd3toolkit::special_day("EASTERMONDAY"),
  rjd3toolkit::special_day("CHRISTMAS"),
  rjd3toolkit::special_day("NEWYEAR")))
htdreg<-rjd3toolkit::calendar_td(x_calendar, frequency=12, start=start(s), length=length(s))
colnames(htdreg)<-c("Mon","Tue","Wed","Thu","Fri","Sat")
easterreg<-rjd3toolkit::easter_variable(frequency=12, start=start(s), length=length(s))
regcal<-cbind(htdreg, easterreg)

# model: BSM with calendar regressors

## set-up
bsm<-rjd3sts::model()

## define components (i.e., atomic blocks)
trend<-rjd3sts::locallineartrend("trend")
seas<-rjd3sts::seasonal("seas", frequency(s), type="HarrisonStevens")
cal<-rjd3sts::reg("regcal", regcal)
noise<-rjd3sts::noise("noise")

## derive the cumulator block
all<-rjd3sts::aggregation("m", list(trend, seas, cal, noise)) # required for the cumulator
c<-rjd3sts::cumul("c", all, period = frequency(sm)/frequency(sq))

## fill model and estimate it
rjd3sts::add(bsm, c)
rslt<-rjd3sts::estimate(bsm, sc)

# results
ss<-rjd3sts::smoothed_states(rslt) # equivalent to rjd3toolkit::result(rslt, "ssf.smoothing.states")
ss_stdev<-rjd3sts::smoothed_states_stdev(rslt)
print(rjd3toolkit::result(rslt, "likelihood.ll"))
print(rjd3toolkit::result(rslt, "parameters"))

s_raw<-ss[,2]+ss[,4]+rowSums(ss[,15:21]*regcal)+ss[,22]
s_sa<-ss[,2]+ss[,22] # sa = trend + noise
plot(s_raw, type='l', xaxt="n", col='orange', ylab="", xlab="", main="BookStores retail")
lines(s_sa, col='blue')
axis(1, seq(1,length(s),12), 1992:2010, cex.axis = .8)
legend("topleft", legend=c("raw", "cvs-cjo"),col=c("orange", "blue"), lty=1, cex=0.8)
```