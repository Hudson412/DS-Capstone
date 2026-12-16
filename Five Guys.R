library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Prepared With Purpose From the way we wrap our burgers to how we flip the patties and source the potatoes, there's a method to everything we do at Five Guys. The In-Store Experience The experience of stepping into a Five Guys is unmistakable. Good music, amazing smells, plenty of peanuts. Whether you're at your hometown store or halfway across the world, this is the place to pull up to a table, unwrap a hot burger, and sink your teeth into something special. REAL FOOD. REALLY FRESH. When we say fresh, we mean it. Every burger starts with fresh, 100% beef patties, cooked to order. Our fries are cut from whole potatoes right in the store. And each morning, our crews tear lettuce, chop onions and slice green peppers and jalapeños, plus a whole lot more. Obsessed With Quality Behind the scenes, we're hyper-focused on every aspect of your meal. Each step of the process is intentional—right down to the way we put your food in the bag. At Five Guys, the burgers and fries may be simple, but the care that goes into it is everything. The Why Behind The Fries A lot of thought and craft goes into our fries. In addition to meticulously sourcing our potatoes, we hand-cut them inside our restaurants, use 100% refined peanut oil and cook our fries twice for optimal texture and taste. Fresh Food. Not Fast Food. Five Guys takes your nutritional and allergy concerns to heart. That's why we supply detailed nutrition and allergen information for the food we serve. Refer to our Nutrition & Allergen Guide for detailed ingredient information."   # CHANGE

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
  filter(word != "five")          # CHANGE
words <- words |> filter(word != "guys")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "five guys")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "five guys",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Five Guys_ All The Way.csv") |>   # CHANGE
  mutate(brand = "five guys") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/five_guys_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/five_guys_songs.csv")          # CHANGE

