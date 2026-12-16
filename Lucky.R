library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Lucky Brand was founded in 1990 with a spirit of reinvention. Rooted in premium denim, Americana and self expression, our brand is for the free-thinkers and the optimists who don't take life too seriously. For those who say, “take-me-as-I-am. Or don't. It's cool.” In the beginning we experimented with vintage jeans, remixing the classic to create something new. Now we make denim AND lifestyle wares. Call it eclectic Americana for all. Our products portray personality through perfectly imperfect, often American-heritage inspired details that bring levity to any look, or situation. Lucky Brand brings The Luckening - that sweet thing that happens during a blah day that reminds you there's always a lighter view. We know great fitting jeans won't change your life, but maybe they can make you feel a little luckier. We say wear Lucky and make good fortune. Feel lucky and you'll find it. Lucky Brand is available in retail locations across North America, select department stores, and always"   # CHANGE

# 2. Load lexicon
vad <- lexicon_nrc_vad()
names(vad) <- c("word", "valence", "arousal", "dominance")

# 3. Turn the text into one word per row
words <- tibble(text = mission) |>
  unnest_tokens(word, text)

# 4. Remove filler words like "the", "and", "is"
words <- words |>
  anti_join(get_stopwords(), by = "word")

# 5. Remove the company's own name (one line per word in the name)
words <- words |>
  filter(word != "lucky")          # CHANGE
words <- words |> filter(word != "brand")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "lucky")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "lucky",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Lucky Brand In-Store Music Playlist.csv") |>   # CHANGE
  mutate(brand = "lucky") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/lucky_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/lucky_songs.csv")          # CHANGE

