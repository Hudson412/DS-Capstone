library(tidyverse)
library(tidytext)
library(textdata)

# 1. Warby Parker's mission statement
mission <- "Warby Parker was founded with a mission: to inspire and impact the world with vision, purpose, and style. We're constantly asking ourselves how we can do more and make a greater impact—and that starts by reimagining everything that a company and industry can be. We want to demonstrate that a business can scale, be profitable, and do good in the world—without charging a premium for it. And we've learned that it takes creativity, empathy, and innovation to achieve that goal. Every idea starts with a problem. Ours was simple: Glasses are too expensive. Our founders were students when one of them lost his glasses on a backpacking trip. The cost of replacing them was so high that he spent the first semester of grad school without them, squinting and complaining. (We don't recommend this.) The others had similar experiences and were amazed at how hard it was to find a pair of great frames that didn't leave their wallets bare. Where were the options? It turns out there's a simple explanation. The eyewear industry is dominated by a single company that has been able to keep prices artificially high while reaping huge profits from consumers who have no other options. Warby Parker was started to create an alternative. By circumventing traditional channels, designing glasses in-house, and engaging with customers directly, we're able to provide higher-quality, better-looking prescription eyewear at a fraction of the going price. We believe that buying glasses should be easy and fun. It should leave you happy and good-looking, with money in your pocket. We also believe that everyone has the right to see. Approximately one billion people around the world need glasses but don't have access to them—so to help address this problem, we work with a handful of partners worldwide to ensure that for every pair of glasses sold, a pair is distributed to someone in need. To date, over 20 million pairs of glasses have been distributed through our Buy a Pair, Give a Pair program. There's nothing complicated about it. Good eyewear, good outcome. Plot twist! In the fall of 2019, we started selling contacts, too. We believe that buying contact lenses should be easy and fun, just like shopping for glasses—and leave you happy, with money in your pocket."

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
  filter(word != "warby", word != "parker")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "warby parker")

brand_scores
write_csv(scored_words |> mutate(brand = "warby parker"), "DS Data/scored/warby_parker_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Warby Parker Store Sounds • March 2019.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "warby parker") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/warby_parker_songs.csv")

