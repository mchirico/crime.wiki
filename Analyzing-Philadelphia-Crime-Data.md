


```r
suppressMessages(library(dplyr))
library(tidyr)
suppressMessages(library(ggmap))
library(ggplot2)
library(readr)
library(lubridate)
library(reshape2)
suppressMessages(library(scales)) 


# Reading in the data
library(RCurl)
File <- getURL("https://raw.githubusercontent.com/mchirico/crime/master/data/philly_crime.csv")
d <- read.csv(text = File,header=TRUE,stringsAsFactors=FALSE)
wd<-function(x) as.POSIXct(strptime(x, '%Y-%m-%d %H:%M:%S',tz='GMT'))
d$mdate = wd(d$DISPATCH_DATE_TIME)
# Remove na's
d=d[complete.cases(d[4:5]),]

# This just make it easier to read
d=tbl_df(d)

# Date range (2006 to 2015 Aug)
max(d$mdate)
min(d$mdate)

# Okay, rank the classification of crime in Philadelphia
counts <- summarise(group_by(d, TEXT_GENERAL_CODE), Counts=length(TEXT_GENERAL_CODE))
counts <- counts[order(-counts$Counts),]
counts
```

| No. |       week|             TEXT_GENERAL_CODE| count |
| ------------- |-------------:| ----------------:|--------:|
| 1 |2006-01-01| Aggravated Assault No Firearm|   108 |
| 2 |2006-01-01         | Burglary Residential |  149 |
| 3 |2006-01-01         |  Motor Vehicle Theft |  148 |
| 4 |2006-01-01         |   Robbery No Firearm |  104 |
| 5 |2006-01-01         |   Theft from Vehicle |  214 |
| 6 |2006-01-01          |              Thefts|   470 |

```r
# Top 6 cimes:
#********************************************
#     Thefts 242754
#     Theft from Vehicle 129652
#     Burglary Residential  85375
#     Aggravated Assault No Firearm  60747
#     Robbery No Firearm 46160
#     Motor Vehicle Theft  45897

# Let's take a look at these top 6. They're listed separately in a grep
# so you can remove or add categories as you wish. We'll store everything
# in a variable x.
x <- filter(d,
         grepl('Thefts',TEXT_GENERAL_CODE) |
         grepl('Theft from Vehicle',TEXT_GENERAL_CODE) |
         grepl('Burglary Residential',TEXT_GENERAL_CODE) |  
         grepl('Aggravated Assault No Firearm',TEXT_GENERAL_CODE)|
           grepl('Robbery No Firearm',TEXT_GENERAL_CODE)|
          grepl('Motor Vehicle Theft',TEXT_GENERAL_CODE))


# Okay, let's break the data down by week. Total number of crimes
# in a week

x$week = floor_date(x$mdate, "week")
# Other options?
#  x$month = floor_date(x$mdate, "month")
#  x$year = floor_date(x$mdate, "year")

z=x %>%
 group_by(week,TEXT_GENERAL_CODE) %>%  
 summarise(count = n())

# Quick Check
z=tbl_df(z)
head(z)

# Okay, let's graph this.

ggplot(z,aes(y=count,x=as.Date(week),
  colour = TEXT_GENERAL_CODE,group = TEXT_GENERAL_CODE))+
  geom_line()+scale_x_date(labels = date_format("%Y-%m")) + 
  ggtitle("Crime in Philadelphia (2006 - 2015)")+
  guides(colour = guide_legend(override.aes = list(alpha=1.0, size=6.0),
                                  title="Type of Crime"))+
  labs(x="Weekly Totals",y="Count")


# This is a bit confusing. Is crime increasing or decreasing? 
# Let's combine the top 6, then, graph it out.

z=x %>%
 group_by(week) %>%  
 summarise(count = n())

ggplot(z,aes(y=count,x=as.Date(week)))+
  geom_line()+scale_x_date(labels = date_format("%Y-%m")) + 
  geom_smooth()+
  ggtitle("Crime in Philadelphia (2006 - 2015)")+
  guides(colour = guide_legend(override.aes = list(alpha=1.0, size=6.0),
                                  title="Top 6 Combined"))+
  labs(x="Weekly Totals",y="Count")

# Hmm... This seems to show it's on the decline

```