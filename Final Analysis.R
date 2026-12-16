# =====================================================================
# Do Brands Sound the Way They Talk?
# Analysis script for the capstone paper
#
# Before running: open R in the project folder, so that the folder
# "DS Data/scored" (the "_songs.csv" and "_words.csv" files) is found.
# Run the script one step at a time.
# =====================================================================

library(tidyverse)
library(ggrepel)

set.seed(1)   # keeps the label positions on the figures the same every time

scored_dir <- "DS Data/scored"
dir.create("DS Data/final_output", showWarnings = FALSE)


# ---------------------------------------------------------------------
# 1. Read every brand's songs file into one table
# ---------------------------------------------------------------------
song_files <- list.files(scored_dir, pattern = "_songs.csv", full.names = TRUE)

songs <- tibble()

for (f in song_files) {
  one_file <- read_csv(f, show_col_types = FALSE,
                       col_select = c(brand, Energy, BPM, `Loud (Db)`, Acoustic, Valence,
                                      brand_arousal, brand_valence, words_matched))
  songs <- bind_rows(songs, one_file)
}

songs <- songs |>
  rename(Loud = `Loud (Db)`) |>
  mutate(brand = str_replace_all(str_to_lower(brand), " ", "_"))


# ---------------------------------------------------------------------
# 2. Make a table with one row per brand
# ---------------------------------------------------------------------
# Each song feature is averaged over the brand's playlist.
brands <- songs |>
  group_by(brand) |>
  summarize(energy        = mean(Energy),
            bpm           = mean(BPM),
            loud          = mean(Loud),
            acoustic      = mean(Acoustic),
            music_valence = mean(Valence),
            text_arousal  = first(brand_arousal),
            text_valence  = first(brand_valence),
            words_matched = first(words_matched),
            n_songs       = n())

nrow(brands)   # CHECK: this should print 30


# ---------------------------------------------------------------------
# 3. Music arousal, then z-scores for the four variables
# ---------------------------------------------------------------------
# Energy, tempo and loudness count up; acousticness counts down.
brands <- brands |>
  mutate(music_arousal = (as.numeric(scale(energy)) + as.numeric(scale(bpm)) +
                          as.numeric(scale(loud)) - as.numeric(scale(acoustic))) / 4)

# z-score: 0 = the average brand, 1 = one standard deviation above the average
brands <- brands |>
  mutate(z_text_arousal  = as.numeric(scale(text_arousal)),
         z_music_arousal = as.numeric(scale(music_arousal)),
         z_text_valence  = as.numeric(scale(text_valence)),
         z_music_valence = as.numeric(scale(music_valence)))

# A readable name for the figures ("cracker_barrel" becomes "cracker barrel")
brands <- brands |>
  mutate(label = str_replace_all(brand, "_", " "))

# Fewest and most scored words for any brand (the paper says 56 to 348)
range(brands$words_matched)


# ---------------------------------------------------------------------
# 4. MAIN RESULT: one correlation for arousal and one for valence (Table 1)
# ---------------------------------------------------------------------
# Both variables are z-scores, so the regression slope IS the correlation (r).
arousal_test <- cor.test(brands$z_text_arousal, brands$z_music_arousal)
valence_test <- cor.test(brands$z_text_valence, brands$z_music_valence)

main_results <- tibble(
  Dimension = c("Arousal", "Valence"),
  r         = c(arousal_test$estimate, valence_test$estimate),
  ci_low    = c(arousal_test$conf.int[1], valence_test$conf.int[1]),
  ci_high   = c(arousal_test$conf.int[2], valence_test$conf.int[2]),
  p_value   = c(arousal_test$p.value, valence_test$p.value),
  r_squared = c(arousal_test$estimate^2, valence_test$estimate^2))

main_results   # r_squared = the share of the differences in music explained by the words

write_csv(main_results, "DS Data/final_output/main_results.csv")


# ---------------------------------------------------------------------
# 5. WORDS: WHICH WORDS ARE BEHIND THE TEXT SCORES? (Tables 2 and 3)
# ---------------------------------------------------------------------
word_files <- list.files(scored_dir, pattern = "_words.csv", full.names = TRUE)

words <- tibble()

for (f in word_files) {
  one_file <- read_csv(f, show_col_types = FALSE,
                       col_select = c(brand, word, valence, arousal))
  words <- bind_rows(words, one_file)
}

words <- words |>
  mutate(brand = str_replace_all(str_to_lower(brand), " ", "_"))

# Total scored words, and how many of them are different words
nrow(words)                # the paper says 3,650
n_distinct(words$word)     # the paper says 1,385

# The most common words across all 30 brands (Table 2)
common_words <- words |>
  group_by(word) |>
  summarize(uses = n(),
            brands = n_distinct(brand),
            valence = first(valence),
            arousal = first(arousal)) |>
  arrange(desc(uses))

head(common_words, 10)

# Share of all scored words that the ten most common words make up
sum(head(common_words$uses, 10))                     # the paper says 316
sum(head(common_words$uses, 10)) / nrow(words)       # the paper says 8.7%

write_csv(common_words, "DS Data/final_output/common_words.csv")

# How much does each word move its brand's score?
# First count how often each brand uses each word, and how many words each brand has.
word_effects <- count(words, brand, word, valence, arousal, name = "times")
words_per_brand <- count(words, brand, name = "n_words")
word_effects <- left_join(word_effects, words_per_brand, by = "brand")

# "push" = how far the word moves its brand's score above (+) or below (-) the average brand.
# "pull" = the same push, measured in standard deviations of the brand scores.
word_effects <- word_effects |>
  mutate(valence_push = times * (valence - mean(brands$text_valence)) / n_words,
         arousal_push = times * (arousal - mean(brands$text_arousal)) / n_words,
         valence_pull = valence_push / sd(brands$text_valence),
         arousal_pull = arousal_push / sd(brands$text_arousal))

# The five words with the biggest pull on a brand's valence score (Table 3)
word_effects |>
  arrange(desc(abs(valence_pull))) |>
  select(brand, word, times, valence, valence_pull) |>
  head(5)

# ...and on a brand's arousal score (Table 3)
word_effects |>
  arrange(desc(abs(arousal_pull))) |>
  select(brand, word, times, arousal, arousal_pull) |>
  head(5)

# How many of the 2,800 brand-and-word pairs move a score by more than half an SD?
nrow(word_effects)                      # the paper says 2,800
sum(abs(word_effects$valence_pull) > 0.5)   # the paper says 3 (valence)
sum(abs(word_effects$arousal_pull) > 0.5)   # the paper says 4 (arousal)

write_csv(word_effects, "DS Data/final_output/word_effects_by_brand.csv")


# ---------------------------------------------------------------------
# 6. REMOVE PRODUCT WORDS AND REDO THE CORRELATIONS (Table 4)
# ---------------------------------------------------------------------
# Some words name what a brand sells (food, coffee, training...) instead of
# describing its mood. The list was written by one rule: words that name a
# product or a category. It was not chosen by looking at the results.
product_words <- c("food", "coffee", "cup", "training", "workout", "fitness",
                   "gym", "beauty", "skin", "skincare", "fragrance", "retail",
                   "store", "stores", "shop", "shopping", "glasses", "eyewear",
                   "frames", "hotel", "hotels", "stay", "travel", "flight",
                   "flights", "airline", "clothing", "clothes", "fashion",
                   "apparel", "shoes", "wear", "product", "products", "menu",
                   "meal", "meals", "restaurant", "burger", "burgers", "fries",
                   "pizza", "drink", "drinks", "tea", "juice", "bread", "fresh",
                   "ingredients", "sneakers", "denim", "collection", "collections")

length(product_words)   # the paper says 54

# Put the list in a small table so we can match it against the words table
product_table <- tibble(word = product_words)

# Which of these words are actually in the data?
# (semi_join keeps only the rows whose word is in the list)
product_found <- semi_join(words, product_table, by = "word")
n_distinct(product_found$word)         # how many of the 54 words appear in the texts
nrow(product_found) / nrow(words)      # the paper says 5.3%

# Remove them and score each brand again (the average of its remaining words)
# (anti_join keeps only the rows whose word is NOT in the list)
words_clean <- anti_join(words, product_table, by = "word")

brands_clean <- words_clean |>
  group_by(brand) |>
  summarize(text_valence = mean(valence),
            text_arousal = mean(arousal),
            n_words      = n())

min(brands_clean$n_words)   # fewest words left for any brand (the paper says 48)

# Add the music scores from the main table (they do not change)
brands_clean <- brands_clean |>
  left_join(select(brands, brand, music_arousal, music_valence), by = "brand")

# z-scores again, because the averages changed
brands_clean <- brands_clean |>
  mutate(z_text_arousal  = as.numeric(scale(text_arousal)),
         z_music_arousal = as.numeric(scale(music_arousal)),
         z_text_valence  = as.numeric(scale(text_valence)),
         z_music_valence = as.numeric(scale(music_valence)))

arousal_clean <- cor.test(brands_clean$z_text_arousal, brands_clean$z_music_arousal)
valence_clean <- cor.test(brands_clean$z_text_valence, brands_clean$z_music_valence)

# The main result next to the result without product words
sensitivity_results <- tibble(
  Dimension         = c("Arousal", "Valence"),
  r_all_words       = c(arousal_test$estimate, valence_test$estimate),
  p_all_words       = c(arousal_test$p.value, valence_test$p.value),
  r_without_product = c(arousal_clean$estimate, valence_clean$estimate),
  ci_low            = c(arousal_clean$conf.int[1], valence_clean$conf.int[1]),
  ci_high           = c(arousal_clean$conf.int[2], valence_clean$conf.int[2]),
  p_without_product = c(arousal_clean$p.value, valence_clean$p.value))

sensitivity_results

write_csv(sensitivity_results, "DS Data/final_output/sensitivity_results.csv")


# ---------------------------------------------------------------------
# 7. FIGURES 1 AND 2
# ---------------------------------------------------------------------
figure1 <- ggplot(brands, aes(x = z_text_arousal, y = z_music_arousal)) +
  geom_smooth(method = "lm", se = FALSE, formula = y ~ x) +
  geom_point() +
  geom_text_repel(aes(label = label), size = 3, max.overlaps = Inf) +
  labs(x = "Brand language arousal (z-score)",
       y = "Brand music arousal (z-score)") +
  theme_minimal()

figure1
ggsave("DS Data/final_output/figure1_arousal.png", figure1, width = 7, height = 6)

figure2 <- ggplot(brands, aes(x = z_text_valence, y = z_music_valence)) +
  geom_smooth(method = "lm", se = FALSE, formula = y ~ x) +
  geom_point() +
  geom_text_repel(aes(label = label), size = 3, max.overlaps = Inf) +
  labs(x = "Brand language valence (z-score)",
       y = "Brand music valence (z-score)") +
  theme_minimal()

figure2
ggsave("DS Data/final_output/figure2_valence.png", figure2, width = 7, height = 6)


# ---------------------------------------------------------------------
# 8. Save the brand table
# ---------------------------------------------------------------------
write_csv(brands, "DS Data/final_output/brand_table.csv")

