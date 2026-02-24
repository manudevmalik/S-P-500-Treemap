library("tidyverse")
library("treemapify")
spy500_ret <- read.csv("spy500_ret.csv")
library("devtools")
install_github("wilkox/treemapify")
spy500_ret %>%
  ggplot(aes(area = Marketcap)) +
  geom_treemap()               
spy500_ret <- spy500_ret %>%
  mutate(return_type = case_when(
    return > 0 ~ "Positive",
    return <= 0 ~ "Negative"
  ))
spy500_ret %>%
  ggplot(aes(area = Marketcap, fill = return_type)) +
  geom_treemap()
spy500_ret %>%
  ggplot(aes(area = Marketcap, fill = return_type)) +
  geom_treemap() +
  scale_fill_manual(values = c("Negative" = "red", "Positive" = "green")) +
  theme(legend.position = "none")
spy500_ret %>%
  ggplot(aes(area = Marketcap, fill = return_type, label = symbol)) +
  geom_treemap() +
  scale_fill_manual(values = c("Negative" = "red", "Positive" = "green")) +
  theme(legend.position = "none") +
  geom_treemap_text(col = "black", place = "bottomleft") +
  labs(
    title = "Stock Returns on 18th October 2024"
  )
spy500_ret %>%
  ggplot(aes(area = Marketcap, fill = return_type, label = symbol, subgroup = Sector)) +
  geom_treemap() +
  scale_fill_manual(values = c("Negative" = "red", "Positive" = "darkgreen")) +
  theme(legend.position = "none") +
  geom_treemap_text(col = "black", place = "bottomleft") +
  labs(
    title = "Stock Returns on 18th October 2024"
  )+
  geom_treemap_subgroup_border(col = "black") +
  geom_treemap_subgroup_text(place = "topleft", grow = F, alpha = 1, colour =
                               "grey", fontface = "italic", min.size = 0, size = 10)


os_share <- read.csv("os_share.csv")
os_share %>%
  ggplot(aes(x = "", y = percentage, fill = os))+
  geom_bar(stat = "identity")
os_share %>%
  ggplot(aes(x = "", y = percentage, fill = os))+
  geom_bar(stat = "identity") +
  coord_polar("y")
os_share %>%
  ggplot(aes(x = "", y = percentage, fill = os))+
  geom_bar(stat = "identity")+
  coord_polar("y") +
  geom_text(aes(y = lab.pos, label = paste(percentage,"%", sep = "")), col = "white")


os_share %>%
  ggplot(aes(x = "", y = percentage, fill = os))+
  geom_bar(stat = "identity")+
  coord_polar("y") +
  geom_text(aes(y = lab.pos, label = c("Windows", "Source", "Mac OS")), col = "white")+
  theme_void() +
  scale_fill_brewer(palette = "Dark2") +
  theme(
    legend.position = "none"
  )

os_share %>%
  ggplot(aes(x = os, y = percentage, fill = os)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  scale_fill_brewer(palette = "Dark2") +
  theme(
    legend.position = "none"
  ) +
  xlab("") +
  ylab("Market Share (%)") +
  labs(
    title = "R Package Downloads by Operating System"
  )

