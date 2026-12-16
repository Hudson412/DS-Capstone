library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "We are Panera Bread And we believe that good food, food you can feel good about, can bring out the best in all of us. Food served in a warm, welcoming environment, by people who care. To us, that's good eating and that's why we're here. Our first bakery-cafe opened in 1987, founded with a secret sourdough starter and the belief that the best part of bread is sharing it. That vision led to the invention of the Fast Casual category with Panera at the forefront, centered around our delicious menu of chef-curated recipes that are crafted with care by our team members. We make food that we are proud to serve our own families, from crave-worthy soups, salads and sandwiches to mac & cheese and sweets. Each recipe is filled with ingredients we feel good about and none of those we don't because we are committed to serving our guests food that feels good in the moment and long after. While our company is now more than 2,200 bakery-cafes strong, our values and belief in the lasting power of a great meal remain as strong as ever. Nothing beats breaking bread together. We believe in serving delicious, freshly prepared food made with carefully selected ingredients that we are proud to serve our own families. Our menu, crafted by chefs and bakers, features classic, comforting dishes, each with an intriguing twist. We're also focused on improving quality and convenience. With investments in technology and operations, we offer omni-channel access to your Panera favorites - like mobile ordering, catering, and Rapid Pick-Up® for to-go orders, Curbside pick-up and delivery - all designed to make things easier for our guests. Elevating Everyday Meals Panera is all in on doing the right things the right way by serving quality food, caring for people, and using resources responsibly. Our signature Panera warmth shows up in how we care for both guests and each other, and by focusing on practical progress and transparency. It Just Meals Good™ Our chefs and bakers are constantly innovating to craft and curate delicious dishes that delight the senses. We aim to craft food that our guests not only crave but can also feel great about eating because of the high-quality ingredients. We believe good food is generous to all: our guests, team members, supply partners, and the planet. Our Food Beliefs serve as a compass, helping us provide meals that are delicious, and made with high-quality, select ingredients.Ingredients - We don't fill our pantry with the artificial preservatives, sweeteners, flavors, and colors from artificial sources that are listed on our No No List. Selective Sourcing - When sourcing ingredients, we carefully consider their origin, freshness, and quality to provide guests with the most deliciousness. That's why we serve items like our Strawberry Poppyseed Salad with Chicken in the summer during peak strawberry season. Humane Treatment - We take animal welfare and health seriously at Panera, which is why we set standards and expectations and aim to work with reputable suppliers across our supply chain.  Learn More Respect for the Planet - Maintaining our supply of high-quality ingredients depends on the health of our planet. We want to empower our guests to make informed choices about their food. Whether they are avoiding an ingredient or looking for vegetarian options, Panera menus accommodate a wide range of diets. To see all nutrition, ingredient and allergen information visit our Allergen and Nutrition page. At Panera, creativity extends from our bakery and culinary creations to the technology in our cafes like our kiosks and Panera App. We are constantly investigating new ingredients, test driving new recipes and developing new technology – all so we can give our guests a personal experience with the most amount of flavor."   # CHANGE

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
  filter(word != "panera")          # CHANGE
words <- words |> filter(word != "bread")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "panera bread")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "panera bread",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Panera Cafe Vibes.csv") |>   # CHANGE
  mutate(brand = "panera bread") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/panera_bread_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/panera_bread_songs.csv")          # CHANGE

