library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mcdonalds's mission statement
mission <- "Our mission is to make delicious feel-good moments easy for everyone. This is how we uniquely feed and foster communities. We serve delicious food people feel good about eating, with convenient locations and hours and affordable prices, and by working hard to offer the speed, choice and personalization our customers expect.  At our best, we don't just serve food, we serve moments of feel-good, all with the lighthearted, unpretentious, welcoming, dependable personality consumers know and love. The backbone of our Brand is, and always has been, a commitment to a set of core values that define who we are and how we run our business and restaurants. When we live our values every day and use them to make decisions - big and small - we define McDonald's as a brand our people, and the people we serve, can trust. Serve We put our customers and people first Inclusion We open our doors to everyone Integrity We do the right thing Community We are good neighbors Family We get better together Our values are the filter through which all business decisions are made because actions are bigger than words. Our strategy is underpinned by our focus on running great restaurants, empowering our people and getting faster, more innovative and more efficient at solving problems for our customers and people. Meeting customers' basic needs is core to what we do, and we do that by using our execution strength. We will elevate our people practices to ensure our people feel welcomed, valued, and part of the McDonald’s community; we live by our values every day and are committed to fostering a safe, respectful and inclusive workplace, providing quality jobs, and making opportunity open to all. Through Accelerating the Organization, we will find and scale the best solutions with speed and agility – driving growth while operating together."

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
  filter(word != "mcdonald's")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "mcdonald's")

brand_scores
write_csv(scored_words |> mutate(brand = "mcdonald's"), "DS Data/scored/mcdonalds_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/McDonald's Wake Up!.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "mcdonald's") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/mcdonalds_songs.csv")

