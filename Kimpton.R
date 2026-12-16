library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Luxury with a Wink Since first introducing the boutique concept to the US in 1981, Kimpton has become world-renowned for its design-led hotels and restaurants, thoughtful perks and amenities, and refreshingly human service style, creating not just a place to stay – but a place to be inspired. Kimpton’s bold, unique take on hospitality has set expectations for the luxury lifestyle segment with the brand’s popularity growing rapidly with properties in sought after urban and resort markets around the world. Today, Kimpton is a global network of design-led properties that act as vibrant hubs for catalyzing authentic human connections in the communities they serve. All about our guests As an intellectual, culturally curious, and social traveller, the Trendsetter Enthusiast is interested in trends but not swayed by them, preferring to discover their own preferences and passions. Confident in their own tastes, they lead rather than follow, often finding themselves inspiring others along the way. They thrive on uncovering the unexpected sides of every destination—from emerging culinary talent to hidden cultural gems.  Their bold, adventurous spirit and love for sharing new experiences make them natural storytellers and vibrant contributors to their social circles. A unique offer for owners With a track record of crafting award-winning hotels, our expert teams will work with you every step of the way to ensure your vibrant property hits the ground running, from developing the hotel’s visual identity to guiding you through a flexible construction process, whether for a new build or adaptive reuse of an historic building. As well as being supported by IHG’s systems, global sales and dedicated Luxury & Lifestyle teams, owners also benefit from our IHG One Rewards loyalty programme of more than 100m members, alongside the invite-only Inner Circle, which provides added perks for Kimpton devotees."   # CHANGE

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
  filter(word != "kimpton")          # CHANGE


# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "kimpton")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "kimpton",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Kimpton Hotel Fontenot.csv") |>   # CHANGE
  mutate(brand = "kimpton") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/kimpton_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/kimpton_songs.csv")          # CHANGE

