library(tidyverse)
library(tidytext)
library(textdata)

# 1. Joe and the Juice's mission statement
mission <- "We have always been about coffee, juice and much more. In JOE & THE JUICE, “a Juicer” is not a machine! We focus 100% on people! Our fundamental purpose is to build a contemporary educational platform for how to prepare all people of our movement for a healthy life filled with aspiration and meaning. Because the world has changed, and what the world needs has changed. We continuously strive to become betterand better at igniting and inspiring everyone across the planet to every day increase their focus on realizing their potential and forming strong social ties to each other. We aim to become one of the most preferred educational institutions recognized and respected by families in generations to come. A JOE & THE JUICE University of Passion & Personal growth. We want to be a family of life lovers, nutrition fanatics, coffee aficionados, hardworking idealists, and adventurers joining ties within our discipline of work, experiencing personal growth and professional development. We want to be ultimately diverse in our approach to the world, and we invite anyone, never to be limited by anyone's background, who can accept our fundamental purpose, goals and disciplines. We strive to develop a culture that delivers an unseen level of meaningfulness in the intersection between our people and our workplace. We do not believe in entitlement - we believe in opportunity! We believe in the power of discipline, responsibility and precision to fuel individuality with humanity. We exist to inspire all people of our movement to everyday be as different as they want - but to never be indifferent. We aim to create a space of intimacy with family ties that makes you feel at home. When you really try, but fail, we forgive. This is what we call INCLUSION. At JOE & THE JUICE the value of money and accomplishment depends on how it's earned. With great respect and focus on our legacy, we build and grow our business to constantly invest in improving our educational platformand making a healthy impact on the planet as we expand our movement and spirit. Therefore, as we measure our operational performance, we equally want to become better and better at measuring meaningfulness, as the level of meaning working for JOE & THE JUICE gives to the life of our Juicers, and - eventually - everybody within our movement. We enjoy being ambitious in all areas of our efforts, and we are vain about the quality we deliver and the positions we keep. We want to be proud of everything we offer, and the attitude with which we offer it.If one day, this mindset is a global standard, we truly believe the world has become a better place! We are JOE & THE JUICE, and we are all about people. We want to be nothing short of WORLD- FAMOUS, and one day, we will be on the cover of Rolling Stone Magazine!"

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
  filter(word != "joe", word != "juice")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "joe and the juice")

brand_scores
write_csv(scored_words |> mutate(brand = "joe and the juice"), "DS Data/scored/joe_juice_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/the MORNINGS.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "joe and the juice") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/joe_juice_songs.csv")

