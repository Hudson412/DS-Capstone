library(tidyverse)
library(tidytext)
library(textdata)

# 1. Urban Outfitters' mission statement
mission <- "Urban Outfitters was founded on the pillars of self-expression, connection, and creativity. Since the opening of our first store, we have been a brand that cultivates a community of individuals, and we're proud to provide an inclusive platform through which our customers, coworkers, partners, and followers can express themselves. At URBN, we Lead With Creativity… Creativity guides our approach to product, environment, experience, and community. It drives our vision, strategy, and decision-making. It touches every job at URBN. Lead With Creativity... to Make an Impact highlights our ambitious plans to apply our creative thinking and entrepreneurial mindset to our industry's challenges in environmental and social responsibility. We are proud of everything we have accomplished but we recognize that this is just the beginning. We are committed to responsible business practices that benefit our employees, shareholders, customers, and the planet. Our Values are the foundation of our Lead with Creativity… to Make an Impact platform, with Respect as the cornerstone of our Impact reporting — Respect our Planet and Respect our People. We work every day to uphold these values and to be held accountable to them by our community. Unite in communicating and collaborating with integrity. Respect our planet, our world, and each other. Build our future through creative entrepreneurship. Nurture meaningful connections with customers and employees. URBN strives to operate in a responsible way, consciously choosing our materials and partners. URBN is establishing and growing new initiatives that support our business and maximize our positive impact on the planet. At URBN, our people are at the heart of what we do. We aim to cultivate a creative entrepreneurial spirit in every employee, empower everyone involved in our supply chain, and always put our customers first. URBN is committed to good corporate governance. Our Impact Committee reports at least annually to our Board of Directors, which represents our shareholders and advises our management team. We also have robust Responsible Business & Sourcing policies and Data Privacy & Security practices."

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
  filter(word != "urban")          # CHANGE
words <- words |> filter(word != "outfitters")   # extra line for a second name word
words <- words |> filter(word != "urbn")   # extra line for a third name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "urban outfitters")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "urban outfitters",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Urban Outfitters _ Heard It At UO.csv") |>   # CHANGE
  mutate(brand = "urban outfitters") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/urban_outfitters_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/urban_outfitters_songs.csv") 

