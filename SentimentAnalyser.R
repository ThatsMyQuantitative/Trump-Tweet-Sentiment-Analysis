setwd("C:\\Users\\Maxci\\Desktop\\Econometrics1\\TrumpTweetSentimentAnalysis")
data = read.csv("TrumpTweetsData.csv")

data$date <- as.Date(data$date, format = "%d/%m/%Y")

# --- GLOBAL PLOT SETTINGS: black background, white text ---
par(bg = "black",           # plot background
    fg = "white",           # axes, tick marks, box
    col.axis = "white",     # axis text
    col.lab = "white",      # axis labels
    col.main = "white",     # main title
    col.sub = "white",      # subtitle
    col = "white")          # default text colour


plot(data$date, data$favorites,
     main = "Number of Favourites on Trump's tweets over time",
     xlab = "Date",
     ylab = "Number of favourites for tweet",
     col = "green")         # point colour
box(col = "white")          # white border box


plot(data$date, data$retweets,
     main = "Number of Retweets on Trump's tweets over time",
     xlab = "Date",
     ylab = "Number of retweets for tweet",
     col = "purple")        # point colour
box(col = "white")          # white border box

##########################################################
reticulate::use_condaenv("r-finbert", required = TRUE)
##########################################################

############################Parsing the tweets through Finbert to determine model scores##############################
library(reticulate)
library(pbapply)

transformers <- import("transformers")
pipeline <- transformers$pipeline

finbert <- pipeline("text-classification",
                    model = "ProsusAI/finbert",
                    device = 0)

results <- pblapply(data$text, finbert)

data$finbert_label <- sapply(results, \(x) x[[1]]$label)
data$finbert_score <- sapply(results, \(x) x[[1]]$score)


saveRDS(data, "data_with_finbert.rds") #save the above variables in the dataset to avoid having to rerun the code to calculate the ratings
data <- readRDS("data_with_finbert.rds") #now reload the dataset back as the dataset with the tweet ratings previously calculated using inference from the model


#produce a histogram of the distribution of negative, neutral and positive ratings for past trump tweets
library(ggplot2)

ggplot(data, aes(x = finbert_label)) +
  geom_bar(fill = "forestgreen", color = "black") +
  labs(
    title = "Distribution of Sentiment Ratings for Trump Tweets (2009 - 2021)",
    x = "Tweet Sentiment Rating",
    y = "Count"
  ) +
  theme(
    plot.background = element_rect(fill = "black"),
    panel.background = element_rect(fill = "black"),
    legend.background = element_rect(fill = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(color = "white"),
    axis.text = element_text(color = "white"),
    plot.title = element_text(color = "white", face = "bold")
  )




#retrive the daily percentage movement of the S&P 500
library(quantmod)
#retrieve all S&P data from 
getSymbols("^GSPC", src = "yahoo", from = "2008-01-01", auto.assign = TRUE)


#convert price data into a dataframe
spx <- data.frame(
  date = index(GSPC),
  close = as.numeric(GSPC$GSPC.Close)
)


#convert the price movements to a percentage daily change
spx <- spx %>%
  dplyr::ungroup() %>%
  dplyr::arrange(date) %>%
  dplyr::mutate(
    pct_change = (close - dplyr::lag(close)) / dplyr::lag(close) * 100
  )


#merge the percentage change with date data in the dataset
data <- merge(data, spx, by = "date", all.x = TRUE)


#convert categorical data to binary data
# value 0 represents negative 
# value 1 represents neutral or positive

data$sentiment_score <- case_when(
  data$finbert_label == "negative" ~ -1,
  data$finbert_label == "neutral" ~ 0,
  data$finbert_label == "positive" ~ 1
)
#calculate the correlation between the setiment score and the daily market percentage movement for the day that tweets were publshed
cor(data$sentiment_score[complete.cases(data$pct_change)],
    data$pct_change[complete.cases(data$pct_change)])
#calculate p-value to test significance
cor.test(data$sentiment_score[complete.cases(data$pct_change)],
    data$pct_change[complete.cases(data$pct_change)])


# p value therefore indicates that there is no statistically significant correlation between the sentiment of trump's tweets and the daily movement in the market 








