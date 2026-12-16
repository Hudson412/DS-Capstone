library(tidyverse)
library(tidytext)
library(textdata)

# 1. Philz's mission statement
mission <- "Our mission at Philz is to Better Days for everyone, every day. Something as simple as a cup of coffee has the power to transform your everyday into something special, so we better days one brewed-to-order cup at a time. We approach every interaction with warmth, sincerity, and care, to raise each other's spirits (while raising a cup). After opening a convenience store in the heart of the Mission District in 1978, Phil spent 25 years learning, experimenting, and blending, with the goal of making a really good cup of coffee. His passion for brewing coffee and building community laid the foundation for the first Philz Coffee shop on January 1, 2003 in the Mission District of San Francisco. What began as a labor of love became a national love affair, with stores across California and Chicago. At Philz, we’re as passionate about great tasting coffee, as we are about our commitment to our community. We specialize in customized coffee blends, made from sustainably sourced green beans from around the world, and skillfully roasted in our roasting facility in Oakland, CA."

# 2. Load lexicon
vad <- lexicon_nrc_vad()
names(vad) <- c("word", "valence", "arousal", "dominance")

# 3. Turn the text into one word per row
words <- tibble(text = mission) |>
  unnest_tokens(word, text)

# 4. Remove filler words like "the", "and", "is"
words <- words |>
  anti_join(get_stopwords(), by = "word")

# 5. Remove the company's own name
words <- words |>
  filter(word != "philz")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "philz")

brand_scores
write_csv(scored_words |> mutate(brand = "philz"), "DS Data/scored/philz_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Philz Coffee Fall Vibes.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "philz") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/philz_songs.csv")

