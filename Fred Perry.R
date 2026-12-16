library(tidyverse)
library(tidytext)
library(textdata)

# 1. Fred Perry's mission statement
mission <- "Fred Perry was the son of a cotton spinner, who went on to become world table tennis champion at 19, before switching to lawn tennis and winning Wimbledon three times with a killer forehand. He honed his self-taught at his local public courts in west London, going on to be a successful Davis Cup captain, winner of 10 majors and the first player to win a Career Grand Slam - Fred remains the only British player ever to achieve this. Yet still, his success was always unexpected, and despite his unprecedented contribution to British tennis, Fred was not accepted by tennis authorities until later in life due to contrasting sharply with the privileged background of most players associated with the sport. In 1984, a statue of Fred was unveiled at Wimbledon - a permanent tribute to the champion. I didn't aspire to be a good sport... champion was good enough for me. I was generally regarded as the best dressed player of my time... I'm a great believer in trying to look the part. It's a fetish with me."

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
  filter(word != "fred", word != "perry")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "fred perry")

brand_scores
write_csv(scored_words |> mutate(brand = "fred perry"), "DS Data/scored/fred_perry_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Fred Perry The Best Songs To Turn Up Loud.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "fred perry") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/fred_perry_songs.csv")

