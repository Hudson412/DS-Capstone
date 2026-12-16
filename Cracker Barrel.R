library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Rooted in hospitality since 1969 About Cracker Barrel Since opening our first Old Country Store in 1969, Cracker Barrel has welcomed generations of guests with one simple belief: a meal has the power to bring people together. Whether you're starting the morning over pancakes, gathering the family for dinner, taking a break on a road trip, or celebrating life's biggest milestones, we've always believed the best moments begin around the table. Who's the Old Timer on the Logo? The Old Timer may have started out as a generic figure on a napkin in 1977, but over the years, he's come to symbolize the warmth, authenticity, and neighborly hospitality that continue to welcome guests today. People at early country stores often gathered around the cracker barrel; an actual barrel filled with crackers that was delivered to the stores, where neighbors exchanged stories, caught up on local happenings and welcomed anyone who pulled up a chair. We chose the name because those simple moments of connection still inspire how we serve our guests today. Real Quality Ingredients Every memorable meal starts with thoughtful ingredients, careful preparation and recipes that have earned their place over the years. From fresh produce and quality proteins to our signature made from scratch biscuits and world-famous buttermilk pancakes, every dish reflects our desire to deliver authentic country cooking. Cooked with Purpose Food with Care Our kitchen is home to the classics guests crave, with each dish prepared to create moments worth gathering around. That's why every plate begins with quality ingredients, thoughtful preparation, and a commitment to serving food that makes you feel as good as it tastes. Enjoy our homestyle cooking anywhere: Whether you're gathering around the kitchen table, feeding the office, celebrating a special occasion or simply bringing home dinner after a busy day, Country Hospitality doesn't end at our front door. Our To-Go, Delivery and Catering options make it easy to enjoy the comfort of Cracker Barrel wherever you're making memories. Bring everyone together with homestyle meals made for sharing. Products & Services Enjoy the comfort of Cracker Barrel beyond the dining room with gifts, pantry favorites and more. More than a meal Every visit to Cracker Barrel includes a little discovery. From our iconic rocking chairs and seasonal décor to nostalgic favorites, fames, candy and pantry staples, the Old Country Store lets you bring the warmth of Country Hospitality home. Whether you're finding the perfect gift, picking up something for the family or simply browsing before your meal, there's always something waiting to be discovered. Our purpose & belief We Believe in the Goodness of Country Hospitality Country Hospitality is more than great food. It's making every guest feel genuinely welcome, serving breakfast with the same care as a holiday meal, or treating first-time visitors like neighbors and regulars like family. It's the small moments that make the biggest difference.For us, Country Hospitality isn't something we say, it's something we practice every day; because serving people has always meant serving up more than a meal."   # CHANGE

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
  filter(word != "cracker")          # CHANGE
words <- words |> filter(word != "barrel")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "cracker barrel")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "cracker barrel",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Official Cracker Barrel Playlist.csv") |>   # CHANGE
  mutate(brand = "cracker barrel") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/cracker_barrel_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/cracker_barrel_songs.csv")          # CHANGE

