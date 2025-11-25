library(ggplot2)
library(dplyr)

set.seed(1221)

data <- read.csv("data.csv") %>%
	mutate(Length = Length/60) %>%
	na.omit()

piece.pred <- predict(lm(Length~ Year + I((Year-1963)*(Year>=1963))+
			 I((Year-1982)*(Year>=1982))+
			 I((Year-1998)*(Year>=1998))+
			 I((Year-2010)*(Year>=2010)),
		 data=data))

ggplot(data, aes(Year, Length))+
       geom_vline(aes(xintercept=1963), linetype="dashed", color="gray")+
       geom_vline(aes(xintercept=1982), linetype="dashed", color="gray")+
       geom_vline(aes(xintercept=1998), linetype="dashed", color="gray")+
       geom_vline(aes(xintercept=2010), linetype="dashed", color="gray")+
       geom_point()+
       geom_line(aes(y=piece.pred,x=Year),linewidth=1,col='blue')+
       theme_bw()+
       annotate(geom="text",x=1962,y=9,label="Cassette")+
       annotate(geom="text",x=1982,y=9,label="CDs")+
       annotate(geom="text",x=1998,y=9,label="MP3 Players")+
       annotate(geom="text",x=2010,y=8.5,label="Streaming")+
       labs(
	    x="Year Created",
	    y="Length (Minutes)",
	    title="Lengths of Top 5 Songs Over the Years",
	    subtitle="Blue is the mean of the top 5 songs of each year"
	    )

print("Vinyl test")

data.vinyl <- data %>%
	filter(Year<1963)

vinyl.model <- lm(Length~Year, data=data.vinyl)

vinyl.bootstrap <- 1:500

for (i in 1:500) {
	vinyl.bootstrap[i] <- summary(
		lm(Length~Year, data=data.vinyl %>%
			group_by(Placement)%>%
			mutate(Length=sample(Length,size=length(Length),replace=TRUE))%>%
			ungroup()))$
				coefficients["Year","Estimate"]
}

mean(abs(vinyl.bootstrap)>=abs(summary(vinyl.model)$coefficients["Year","Estimate"]))

print("Cassette test")

data.cassettes <- data %>%
	filter(Year>=1963 & Year<1982)

cassette.model <- lm(Length~Year, data=data.cassettes)

cassette.bootstrap <- 1:500

for (i in 1:500) {
	cassette.bootstrap[i] <- summary(
		lm(Length~Year, data=data.cassettes %>%
			group_by(Placement)%>%
			mutate(Length=sample(Length,size=length(Length),replace=TRUE))%>%
			ungroup()))$
				coefficients["Year","Estimate"]
}

mean(abs(cassette.bootstrap)>=abs(summary(cassette.model)$coefficients["Year","Estimate"]))
mean(cassette.bootstrap>=summary(cassette.model)$coefficients["Year","Estimate"])
mean(cassette.bootstrap<=summary(cassette.model)$coefficients["Year","Estimate"])

print("CD test")

data.CD <- data %>%
	filter(Year>=1982 & Year<1998)

CD.model <- lm(Length~Year, data=data.CD)

CD.bootstrap <- 1:500

for (i in 1:500) {
	CD.bootstrap[i] <- summary(
		lm(Length~Year, data=data.CD %>%
			group_by(Placement)%>%
			mutate(Length=sample(Length,size=length(Length),replace=TRUE))%>%
			ungroup()))$
				coefficients["Year","Estimate"]
}

mean(abs(CD.bootstrap)>=abs(summary(CD.model)$coefficients["Year","Estimate"]))
mean(CD.bootstrap>=summary(CD.model)$coefficients["Year","Estimate"])
mean(CD.bootstrap<=summary(CD.model)$coefficients["Year","Estimate"])

print("MP3 test")

data.MP3 <- data %>%
	filter(Year>=1998 & Year<2010)

MP3.model <- lm(Length~Year, data=data.MP3)

MP3.bootstrap <- 1:500

for (i in 1:500) {
	MP3.bootstrap[i] <- summary(
		lm(Length~Year, data=data.MP3 %>%
			group_by(Placement)%>%
			mutate(Length=sample(Length,size=length(Length),replace=TRUE))%>%
			ungroup()))$
				coefficients["Year","Estimate"]
}

mean(abs(MP3.bootstrap)>=abs(summary(MP3.model)$coefficients["Year","Estimate"]))

print("Streaming test")

data.Streaming <- data %>%
	filter(Year>=2010)

Streaming.model <- lm(Length~Year, data=data.Streaming)

Streaming.bootstrap <- 1:500

for (i in 1:500) {
	Streaming.bootstrap[i] <- summary(
		lm(Length~Year, data=data.Streaming %>%
			group_by(Placement)%>%
			mutate(Length=sample(Length,size=length(Length),replace=TRUE))%>%
			ungroup()))$
				coefficients["Year","Estimate"]
}

mean(abs(Streaming.bootstrap)>=abs(summary(Streaming.model)$coefficients["Year","Estimate"]))
mean(Streaming.bootstrap>=summary(Streaming.model)$coefficients["Year","Estimate"])
mean(Streaming.bootstrap<=summary(Streaming.model)$coefficients["Year","Estimate"])
