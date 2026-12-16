library(tidyverse)
library(tidytext)
library(textdata)

# 1. Chipotle's mission statement
mission <- "We believe that food has the power to change the world. We do it by being real. Chipotle was born of the radical belief that there is a connection between how food is raised and prepared, and how it tastes. Real is better. Better for You, Better for People, Better for Our Planet. It may be the hard way to do things, but it's the right way. This isn't just food for thought. It's thought for food. Being real means... making food fresh every day. No artificial flavors, colors, or preservatives. No freezers, can openers, or shortcuts. Being real means... being committed: One of the first national restaurant brands to commit to goals on local and organic produce. First national restaurant brand to commit to using only responsibly raised meat with some of the highest animal welfare standards."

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
  filter(word != "chipotle")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "chipotle")

brand_scores
write_csv(scored_words |> mutate(brand = "chipotle"), "DS Data/scored/chipotle_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Chipotle Music (1).csv")

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "chipotle") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/chipotle_songs.csv")

