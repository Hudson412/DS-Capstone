library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "OUR ROOTS Back in the 1970's, a young man named Dick Hayne planted a seed in the maze of streets and trees that make up West Philadelphia, Pennsylvania. He opened what was then called “The Free People's Store.” Free People nurtured the young people who lived and shopped there, who looked for a little of their own freedom in the clothes they wore. As Dick's store grew from one to two, the name was changed from Free People to Urban Outfitters. In time, his wife Meg came on to tend Urban's private label division, which crafted an apparel line exclusive to Urban Outfitters. Demand was almost immediate and to meet this overwhelming need, she and Dick decided to create a wholesale line. It was very well-received, so much so that Dick separated the businesses. For a while, the wholesale line took on many personalities: Bulldog, Ecote, Cooperative, Anthropologie, and then in 1984 a new life was breathed into the name Free People. And that's us. After many internal conversations, we agreed that our work reflected the ethos of a woman with a penchant for something unique, rich with a story to later be told through travel and unique styling moments. Someone for whom creativity, individuality, and care and community-building are paramount. At our start, Free People was known primarily for creating novelty sweaters, wovens, knits and denim. But in 2001, we realized the importance of looking at our collection as an opportunity to complement vs solely stand out. So we began designing with more intention, to satiate our community's want of clothing that catered to their intelligence, creativity AND individuality, while maintaining our quality standards. Today, that looks like purposeful lifestyle outfitting by way of apparel, accessories, activewear, and beauty + wellness. Within the apparel realm, we've also developed several sub-brands - which honor the Free People aesthetic but are distinct enough to stand on their own: - We The Free: Our heritage-inspired line of denim, heirloom-worthy jackets and tops, and accessories - Intimately FP: Made-to-be-seen bras, slips, undies, and loungewear - free-est: Our “everyday, anywear” line of responsibly crafted, versatile and airy sets and pieces, dresses, and swimwear (formerly named FP Beach and Endless Summer) In addition to our site (US, UK, France) and app experiences, Free People operates four wholesale showrooms - in New York, Los Angeles, Dallas and London - and sells in over 2000 specialty stores worldwide, including Nordstrom, Selfridges, Revolve, and Bloomingdales. Our first brick-and-mortar boutique opened in Paramus, NJ in Fall 2002, with over 180 stores now operating throughout the United States, Canada, and Europe. No matter where or how you find us, we are here for you, and work tirelessly to provide you the same boutique experience throughout those touchpoints. And always Crafted for the Creative Spirit."   # CHANGE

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
  filter(word != "free")          # CHANGE
words <- words |> filter(word != "people")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "free people")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "free people",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Free People GRWFP.csv") |>   # CHANGE
  mutate(brand = "free people") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/free_people_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/free_people_songs.csv")          # CHANGE

