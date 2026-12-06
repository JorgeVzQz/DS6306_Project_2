# DS 6306 Final Project - NYC Yellow Taxi Tipping Shiny App
# Jorge Vazquez and Ruby (Jorge's Method)
#
# Make sure these 3 files are in the same folder:
#   app.R
#   taxi_clean.csv          (saved by the cleaning code in our Rmd)
#   project_findings.txt    (our findings, used by the "Ask a Question" tab)
# Then open app.R in RStudio and click "Run App".
#
# The GODEL language model runs in Python through the reticulate package.
# Run setup_GODEL.R ONE time first to install it. If GODEL is not set up,
# the app still works and answers with the best matching sentences instead.

#install.packages("shiny")
#install.packages("tidyverse")
#install.packages("tm")
#install.packages("reticulate")
library(shiny)
library(tidyverse)
library(tm)          # for stopwords(), same as Unit 5
library(reticulate)  # lets R use Python (Hugging Face transformers)

########################################################################
# 1. Load and prepare the data
########################################################################

taxi = read.csv("taxi_clean.csv", header = TRUE)

# Put the categories back in order (read.csv loses the factor order)
taxi$month_name = factor(taxi$month_name, levels = c("June", "December"))
taxi$time_bin = factor(taxi$time_bin, levels = c("Morning Rush", "Midday", "Evening Rush", "Night", "Late Night"))
taxi$pickup_group = factor(taxi$pickup_group, levels = c("Airport", "Manhattan"))

# Pre-tip bill (same as the Rmd)
taxi$bill = taxi$total_amount - taxi$tip_amount

# Distance groups (same as the Rmd)
taxi$distanceGroup = cut(taxi$trip_distance, breaks = c(0, 1, 2, 5, 10, 100),
                         labels = c("0-1", "1-2", "2-5", "5-10", "10+"))

########################################################################
# 2. Fit the final model (Model 5) the same way as the Rmd
########################################################################

# Find outliers with the residuals
fitAll = lm(tip_amount ~ bill + trip_distance * pickup_group + time_bin + month_name, data = taxi)
resSE = summary(fitAll)$sigma
taxi_model = taxi[abs(fitAll$residuals) <= 3 * resSE, ]

# Model 5 on the data without outliers
Model5_fit = lm(tip_amount ~ bill + trip_distance * pickup_group + time_bin + month_name, data = taxi_model)

# Results from our Rmd (75/25 train / test split)
modelCompare = data.frame(Model = c("Model 1: Distance only",
                                    "Model 2: Fare + location + time + month",
                                    "Model 3: + tolls, duration, distance x location",
                                    "Model 4: + fare squared",
                                    "Model 3 (no outliers)",
                                    "Model 5: Bill + distance x location + time + month (no outliers)",
                                    "Model 6: Manhattan metered trips only"),
                          RMSE = c(2.57, 2.40, 2.36, 2.33, 1.61, 1.59, 1.41),
                          MAE = c(1.49, 1.34, 1.34, 1.33, 1.08, 1.07, 0.95),
                          MeetsGoal = c("No", "No", "No", "No", "Yes", "Yes", "Yes"))

########################################################################
# 3. RAG (Retrieval-Augmented Generation) set up
#    Same steps as the class RAG: chunk the text, turn chunks into
#    vectors, find the chunks closest to the question, answer from them.
#    Here the vectors are TF-IDF word vectors made in R instead of BERT.
########################################################################

# Step 1: Read the findings file and split it into chunks (one chunk per "###" section)
findingsLines = readLines("project_findings.txt")
chunkStarts = which(str_detect(findingsLines, "^### "))
chunkIDs = str_replace(findingsLines[chunkStarts], "^### ", "")
chunks = c()
for (i in 1:length(chunkStarts))
{
  startLine = chunkStarts[i] + 1
  endLine = ifelse(i < length(chunkStarts), chunkStarts[i + 1] - 1, length(findingsLines))
  chunks[i] = str_squish(str_c(findingsLines[startLine:endLine], collapse = " "))
}

# Step 2: Clean text into important words (like Unit 5: take out punctuation and stopwords)
cleanWords = function(text)
{
  text = tolower(text)
  text = str_replace_all(text, "[^[:alnum:] ]", " ")
  words = unlist(str_split(text, "\\s+"))
  words = words[words != "" & !(words %in% stopwords())]
  # simple plural fix so "tips" matches "tip"
  words = ifelse(nchar(words) > 3 & str_ends(words, "s"), str_sub(words, 1, -2), words)
  words
}

chunkWords = lapply(chunks, cleanWords)
vocab = unique(unlist(chunkWords))

# Step 3: Vectorize with TF-IDF (words that are in fewer chunks get more weight)
docFreq = sapply(vocab, function(w) sum(sapply(chunkWords, function(cw) w %in% cw)))
idf = log(length(chunks) / docFreq) + 1

makeVector = function(words)
{
  counts = table(factor(words[words %in% vocab], levels = vocab))
  as.numeric(counts) * idf
}

cosineSim = function(v1, v2)
{
  if (sum(v1^2) == 0 | sum(v2^2) == 0) return(0)
  sum(v1 * v2) / (sqrt(sum(v1^2)) * sqrt(sum(v2^2)))
}

chunkVectors = lapply(chunkWords, makeVector)

# Step 4: Retrieve the closest chunks to a question
retrieveChunks = function(question, top_k = 3)
{
  qVector = makeVector(cleanWords(question))
  sims = sapply(chunkVectors, function(v) cosineSim(qVector, v))
  ord = order(sims, decreasing = TRUE)[1:top_k]
  data.frame(Rank = 1:top_k, Section = chunkIDs[ord], Similarity = round(sims[ord], 3),
             Text = chunks[ord])
}

# Step 5: Answer the question with the best sentences from the best chunk
answerQuestion = function(question)
{
  results = retrieveChunks(question, top_k = 3)
  if (results$Similarity[1] < 0.05)
  {
    return("Sorry, I couldn't find that in our project findings. Try asking about December vs. June, airport vs. Manhattan, time of day, trip distance, or the model.")
  }
  sentences = unlist(str_split(results$Text[1], "(?<=[.!?])\\s+"))
  qVector = makeVector(cleanWords(question))
  sentenceSims = sapply(sentences, function(s) cosineSim(qVector, makeVector(cleanWords(s))))
  best = sort(order(sentenceSims, decreasing = TRUE)[1:min(2, length(sentences))])
  str_c(sentences[best], collapse = " ")
}

########################################################################
# 3b. Generation step: GODEL language model from Hugging Face
#     Same as Part 2 of our class RAG notebook: the question and the
#     retrieved chunks are passed to GODEL so it can write the answer.
########################################################################

# "base" is about 1 GB and much faster on a laptop than "large" (a few GB).
# To use the same model as class, change it to "microsoft/GODEL-v1_1-large-seq2seq"
godelName = "microsoft/GODEL-v1_1-base-seq2seq"

godelReady = FALSE
tryCatch({
  use_virtualenv("r-reticulate", required = FALSE)
  transformers = import("transformers")
  llmTokenizer = transformers$AutoTokenizer$from_pretrained(godelName)
  llmModel = transformers$AutoModelForSeq2SeqLM$from_pretrained(godelName)
  godelReady = TRUE
  message("GODEL loaded: ", godelName)
}, error = function(e) {
  message("GODEL could not be loaded, so the app will answer with retrieved sentences only. Run setup_GODEL.R first. Error: ", conditionMessage(e))
})

generateAnswer = function(question, top_k = 3)
{
  if (!godelReady) return(answerQuestion(question))
  results = retrieveChunks(question, top_k = top_k)
  if (results$Similarity[1] < 0.05) return(answerQuestion(question))

  # Combine retrieved chunks (like combined_text in the class notebook)
  knowledge = str_c(results$Text, collapse = " ")

  # GODEL's input format: an instruction, the question, and the knowledge
  prompt = str_c("Instruction: given a dialog context and related knowledge, you need to answer the question based on the knowledge. ",
                 "[CONTEXT] ", question, " [KNOWLEDGE] ", knowledge)

  llmInputs = llmTokenizer(prompt, return_tensors = "pt", truncation = TRUE, max_length = 1024L)
  llmOutputs = llmModel$generate(input_ids = py_get_item(llmInputs, "input_ids"),
                                 attention_mask = py_get_item(llmInputs, "attention_mask"),
                                 max_length = 128L, num_beams = 5L, early_stopping = TRUE)
  llmTokenizer$decode(py_get_item(llmOutputs, 0L), skip_special_tokens = TRUE)
}

########################################################################
# 4. RAG evaluation: test questions with known answers
########################################################################

testQuestions = data.frame(
  Question = c("Do people tip more in December?",
               "Do airport riders tip more than Manhattan riders?",
               "What time of day has the best tips?",
               "How does trip distance affect the tip?",
               "How accurate is the prediction model?",
               "How did you handle outliers?",
               "What data did you use?",
               "How much of tipping is unexplained?",
               "Does distance matter more in Manhattan or at the airport?",
               "Were the model assumptions met?",
               "Do JFK flat fare riders tip differently than Manhattan metered riders?",
               "Do people tip more on weekends or weekdays?",
               "What is the correlation between fare and tip?",
               "How does the Manhattan metered model compare to Model 5?"),
  CorrectSection = c("december", "airport", "timeofday", "distance", "model",
                     "outliers", "data", "unexplained", "interaction", "assumptions",
                     "jfk", "weekend", "correlation", "model6"),
  ReferenceAnswer = c("December tips were slightly higher, $4.47 vs. $4.32, but the difference is very small in practice.",
                      "Airport riders tip more in dollars, $11.83 vs. $3.73, but a lower percent of the fare, 21.3% vs. 25.2%.",
                      "The evening rush from 4 PM to 7 PM has the highest tip percent, about 26%.",
                      "Longer trips get bigger tips in dollars but a smaller tip percent.",
                      "The model has an RMSE of 1.59 and an MAE of 1.07, which meets the goal.",
                      "Trips more than 3 residual standard errors from the regression line were outliers, about 2% of trips.",
                      "We used TLC Yellow Taxi credit card trips from June 2024 and December 2024.",
                      "The model explains about 81% of the variation in tips, so about 19% is unexplained.",
                      "Distance matters more in Manhattan, about $0.74 per mile compared to $0.48 per mile at the airport.",
                      "The residuals have heavy tails and a fan shape, but with this many trips the estimates are reliable.",
                      "JFK flat fare riders tip more in dollars, $13.98 vs. $3.36, but a lower percent of the fare, 20.0% vs. 25.5%.",
                      "Weekday riders tip slightly more than weekend riders, 25.2% vs. 24.1% of the fare.",
                      "Fare has the strongest correlation with the tip amount, 0.79, followed by distance and duration.",
                      "Model 6 has an RMSE of 1.41 and an MAE of 0.95 but an R-squared of 0.45, lower than Model 5's 0.81.")
)

# ROUGE-1 F1: how many words the app's answer shares with the reference answer
rouge1 = function(answer, reference)
{
  a = cleanWords(answer)
  r = cleanWords(reference)
  if (length(a) == 0 | length(r) == 0) return(0)
  allWords = unique(c(a, r))
  overlap = sum(pmin(table(factor(a, levels = allWords)), table(factor(r, levels = allWords))))
  precision = overlap / length(a)
  recall = overlap / length(r)
  if (overlap == 0) return(0)
  2 * precision * recall / (precision + recall)
}

evalTable = testQuestions
evalTable$Retrieved = ""
evalTable$Top1Correct = FALSE
evalTable$Top3Correct = FALSE
evalTable$CosineSim = 0
evalTable$ROUGE1 = 0
for (i in 1:nrow(evalTable))
{
  results = retrieveChunks(evalTable$Question[i], top_k = 3)
  answer = answerQuestion(evalTable$Question[i])
  evalTable$Retrieved[i] = results$Section[1]
  evalTable$Top1Correct[i] = results$Section[1] == evalTable$CorrectSection[i]
  evalTable$Top3Correct[i] = evalTable$CorrectSection[i] %in% results$Section
  evalTable$CosineSim[i] = round(cosineSim(makeVector(cleanWords(answer)), makeVector(cleanWords(evalTable$ReferenceAnswer[i]))), 3)
  evalTable$ROUGE1[i] = round(rouge1(answer, evalTable$ReferenceAnswer[i]), 3)
}

evalSummary = data.frame(Metric = c("Top-1 Retrieval Accuracy", "Top-3 Hit Rate",
                                    "Mean Cosine Similarity (answer vs. reference)",
                                    "Mean ROUGE-1 F1 (answer vs. reference)"),
                         Value = c(mean(evalTable$Top1Correct), mean(evalTable$Top3Correct),
                                   mean(evalTable$CosineSim), mean(evalTable$ROUGE1)))

# Same metrics for the GODEL answers (run with a button in the app since GODEL takes a few seconds per question)
evaluateGODEL = function()
{
  godelEval = testQuestions %>% select(Question, ReferenceAnswer)
  godelEval$GODELAnswer = ""
  godelEval$CosineSim = 0
  godelEval$ROUGE1 = 0
  for (i in 1:nrow(godelEval))
  {
    answer = generateAnswer(godelEval$Question[i])
    godelEval$GODELAnswer[i] = answer
    godelEval$CosineSim[i] = round(cosineSim(makeVector(cleanWords(answer)), makeVector(cleanWords(godelEval$ReferenceAnswer[i]))), 3)
    godelEval$ROUGE1[i] = round(rouge1(answer, godelEval$ReferenceAnswer[i]), 3)
  }
  godelEval
}

########################################################################
# 5. User Interface
########################################################################

ui = fluidPage(

  # App title ----
  titlePanel("NYC Yellow Taxi Tipping: Summer (June) vs. Holiday Season (December) 2024"),

  # Sidebar layout with input and output definitions ----
  sidebarLayout(

    # Sidebar panel for inputs ----
    sidebarPanel(
      checkboxGroupInput(inputId = "month", label = "Month:",
                         choices = c("June", "December"), selected = c("June", "December")),
      checkboxGroupInput(inputId = "pickup", label = "Pickup Location:",
                         choices = c("Airport", "Manhattan"), selected = c("Airport", "Manhattan")),
      checkboxGroupInput(inputId = "timebin", label = "Time of Day:",
                         choices = levels(taxi$time_bin), selected = levels(taxi$time_bin)),
      radioButtons(inputId = "metric", label = "Show tips as:",
                   choices = c("Tip % of fare" = "tip_pct", "Tip $" = "tip_amount")),
      hr(),
      helpText("Data: NYC TLC Yellow Taxi trips, credit card only, airport and Manhattan pickups,",
               "50,000 random trips from each month."),
      width = 3
    ),

    # Main panel for displaying outputs ----
    mainPanel(
      tabsetPanel(

        tabPanel("Overview",
                 h4("Summary of the selected trips"),
                 tableOutput("summaryTable"),
                 plotOutput("histPlot")),

        tabPanel("Airport vs. Manhattan",
                 plotOutput("airportPlot"),
                 tableOutput("airportTable")),

        tabPanel("Time of Day",
                 plotOutput("timePlot"),
                 plotOutput("hourPlot")),

        tabPanel("Trip Distance",
                 plotOutput("distPlot"),
                 plotOutput("scatterPlot")),

        tabPanel("Prediction Model",
                 h4("Model comparison (goal: RMSE <= 2 and MAE <= 1.5)"),
                 tableOutput("modelTable"),
                 h4("Predict a tip with Model 5"),
                 fluidRow(
                   column(4, numericInput("predBill", "Pre-tip bill ($):", value = 25, min = 5, max = 300),
                             numericInput("predDist", "Trip distance (miles):", value = 3, min = 0.1, max = 70)),
                   column(4, selectInput("predPickup", "Pickup location:", choices = c("Manhattan", "Airport")),
                             selectInput("predTime", "Time of day:", choices = levels(taxi$time_bin))),
                   column(4, selectInput("predMonth", "Month:", choices = c("June", "December")))
                 ),
                 h3(textOutput("predText")),
                 plotOutput("residPlot")),

        tabPanel("Ask a Question",
                 h4("Ask a question about our project in plain English"),
                 helpText("Examples: Do people tip more in December? | Do airport riders tip more? |",
                          "What time of day has the best tips? | How accurate is the model?"),
                 textInput("question", label = NULL, value = "", width = "100%",
                           placeholder = "Type your question here"),
                 actionButton("ask", "Ask"),
                 h4("Answer (written by GODEL)"),
                 wellPanel(textOutput("answerText")),
                 h4("Best matching sentences from our findings"),
                 wellPanel(textOutput("retrievedText")),
                 h4("Where the answer came from (top 3 matching sections)"),
                 tableOutput("sourceTable")),

        tabPanel("RAG Evaluation",
                 h4("How well does the question answering work?"),
                 helpText("14 test questions with known answers. Retrieval accuracy checks if the right section was found.",
                          "Cosine similarity and ROUGE-1 compare the answer to the reference answer (0 = no match, 1 = perfect)."),
                 h4("Retrieval (no language model)"),
                 tableOutput("evalSummaryTable"),
                 tableOutput("evalDetailTable"),
                 h4("GODEL answers"),
                 helpText("Click to run all 14 test questions through GODEL (takes about a minute)."),
                 actionButton("runGODELEval", "Evaluate GODEL"),
                 tableOutput("godelSummaryTable"),
                 tableOutput("godelDetailTable"))
      ),
      width = 9
    )
  )
)

########################################################################
# 6. Server
########################################################################

server = function(input, output) {

  # Trips that match the sidebar filters
  filtered = reactive({
    validate(need(length(input$month) > 0 & length(input$pickup) > 0 & length(input$timebin) > 0,
                  "Please pick at least one option for each filter."))
    d = taxi %>% filter(month_name %in% input$month,
                        pickup_group %in% input$pickup,
                        time_bin %in% input$timebin)
    d$value = d[[input$metric]]
    d
  })

  yLabel = reactive({
    ifelse(input$metric == "tip_pct", "Mean Tip (% of fare)", "Mean Tip ($)")
  })

  # Overview ----
  output$summaryTable = renderTable({
    filtered() %>% group_by(month_name) %>%
      summarize(Trips = n(), MeanTip = mean(tip_amount), MeanTipPct = mean(tip_pct),
                MedianTipPct = median(tip_pct), PercentNoTip = mean(tip_amount == 0) * 100)
  })

  output$histPlot = renderPlot({
    filtered() %>% ggplot(aes(x = value, fill = month_name)) + geom_histogram(bins = 40, alpha = .6, position = "identity") +
      ggtitle("Distribution of Tips") + xlab(ifelse(input$metric == "tip_pct", "Tip (% of fare)", "Tip ($)")) +
      ylab("Number of Trips") + labs(fill = "Month")
  })

  # Airport vs. Manhattan ----
  output$airportPlot = renderPlot({
    filtered() %>% group_by(pickup_group, month_name) %>%
      summarize(meanValue = mean(value)) %>%
      ggplot(aes(x = pickup_group, y = meanValue, fill = month_name)) + geom_col(position = "dodge") +
      geom_text(aes(label = round(meanValue, 2)), position = position_dodge(width = .9), vjust = -.3) +
      ggtitle("Airport vs. Manhattan") + xlab("Pickup Location") + ylab(yLabel()) + labs(fill = "Month")
  })

  output$airportTable = renderTable({
    filtered() %>% group_by(pickup_group, month_name) %>%
      summarize(Trips = n(), MeanTip = mean(tip_amount), MeanTipPct = mean(tip_pct),
                MeanFare = mean(fare_amount), PercentNoTip = mean(tip_amount == 0) * 100)
  })

  # Time of Day ----
  output$timePlot = renderPlot({
    filtered() %>% group_by(time_bin, month_name) %>%
      summarize(meanValue = mean(value)) %>%
      ggplot(aes(x = time_bin, y = meanValue, fill = month_name)) + geom_col(position = "dodge") +
      geom_text(aes(label = round(meanValue, 2)), position = position_dodge(width = .9), vjust = -.3) +
      ggtitle("Tips by Time of Day") + xlab("Time of Day") + ylab(yLabel()) + labs(fill = "Month")
  })

  output$hourPlot = renderPlot({
    filtered() %>% group_by(hour, month_name) %>%
      summarize(meanValue = mean(value)) %>%
      ggplot(aes(x = hour, y = meanValue, color = month_name)) + geom_point() + geom_line() +
      ggtitle("Tips by Hour of Pickup") + xlab("Hour of Pickup (0 = midnight)") + ylab(yLabel()) + labs(color = "Month")
  })

  # Trip Distance ----
  output$distPlot = renderPlot({
    filtered() %>% group_by(distanceGroup, month_name) %>%
      summarize(meanValue = mean(value)) %>%
      ggplot(aes(x = distanceGroup, y = meanValue, fill = month_name)) + geom_col(position = "dodge") +
      geom_text(aes(label = round(meanValue, 2)), position = position_dodge(width = .9), vjust = -.3) +
      ggtitle("Tips by Trip Distance") + xlab("Trip Distance (miles)") + ylab(yLabel()) + labs(fill = "Month")
  })

  output$scatterPlot = renderPlot({
    d = filtered()
    set.seed(6)
    d = d %>% sample_n(min(3000, nrow(d)))
    d %>% ggplot(aes(x = trip_distance, y = value, color = pickup_group)) + geom_point(alpha = .3) +
      geom_smooth(method = "lm") +
      ggtitle("Tip vs. Trip Distance (random 3,000 trips)") + xlab("Trip Distance (miles)") +
      ylab(ifelse(input$metric == "tip_pct", "Tip (% of fare)", "Tip ($)")) + labs(color = "Pickup")
  })

  # Prediction Model ----
  output$modelTable = renderTable({
    modelCompare
  })

  output$predText = renderText({
    newTrip = data.frame(bill = input$predBill, trip_distance = input$predDist,
                         pickup_group = factor(input$predPickup, levels = c("Airport", "Manhattan")),
                         time_bin = factor(input$predTime, levels = levels(taxi$time_bin)),
                         month_name = factor(input$predMonth, levels = c("June", "December")))
    pred = predict(Model5_fit, newdata = newTrip, interval = "prediction")
    str_c("Predicted tip: $", round(pred[1], 2),
          " (", round(pred[1] / input$predBill * 100, 1), "% of the bill)",
          "   |   95% prediction interval: $", round(max(0, pred[2]), 2), " to $", round(pred[3], 2))
  })

  output$residPlot = renderPlot({
    set.seed(6)
    idx = sample(1:length(Model5_fit$residuals), 5000)
    plot(Model5_fit$fitted.values[idx], Model5_fit$residuals[idx],
         main = "Model 5: Residuals v. Fitted Values (random 5,000 trips)",
         xlab = "Fitted Values", ylab = "Residuals")
    abline(h = 0, col = "red")
  })

  # Ask a Question (RAG) ----
  answerResult = eventReactive(input$ask, {
    validate(need(input$question != "", "Type a question and click Ask."))
    if (godelReady) {
      godelAnswer = generateAnswer(input$question)
    } else {
      godelAnswer = "GODEL is not set up, so only the retrieved sentences are shown below. Run setup_GODEL.R to turn it on."
    }
    list(answer = godelAnswer,
         retrieved = answerQuestion(input$question),
         sources = retrieveChunks(input$question, top_k = 3))
  })

  output$answerText = renderText({
    answerResult()$answer
  })

  output$retrievedText = renderText({
    answerResult()$retrieved
  })

  output$sourceTable = renderTable({
    answerResult()$sources
  })

  # RAG Evaluation ----
  output$evalSummaryTable = renderTable({
    evalSummary
  }, digits = 3)

  output$evalDetailTable = renderTable({
    evalTable %>% select(Question, CorrectSection, Retrieved, Top1Correct, Top3Correct, CosineSim, ROUGE1)
  }, digits = 3)

  godelResults = eventReactive(input$runGODELEval, {
    validate(need(godelReady, "GODEL is not set up. Run setup_GODEL.R first."))
    evaluateGODEL()
  })

  output$godelSummaryTable = renderTable({
    data.frame(Metric = c("Mean Cosine Similarity (GODEL answer vs. reference)",
                          "Mean ROUGE-1 F1 (GODEL answer vs. reference)"),
               Value = c(mean(godelResults()$CosineSim), mean(godelResults()$ROUGE1)))
  }, digits = 3)

  output$godelDetailTable = renderTable({
    godelResults() %>% select(Question, GODELAnswer, CosineSim, ROUGE1)
  }, digits = 3)
}

shinyApp(ui, server)
