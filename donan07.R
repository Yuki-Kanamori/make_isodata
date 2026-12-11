require(tidyverse)
require(readxl)
require(ggplot2)

dir_input = "/Users/Yuki/Library/CloudStorage/Dropbox/isodata/donan/07/"
dir_save = "/Users/Yuki/Library/CloudStorage/Dropbox/isodata/donan/"

list = list.files(dir_input)

df = NULL
for(i in 1:length(list)){
  sheet = excel_sheets(paste0(dir_input, list[i]))
  
  temp2 = NULL
  for(j in 1:length(sheet)){
    temp = read_excel(path = paste0(dir_input, list[i]),
                      range = "B4:K23",
                      sheet = sheet[j], 
                      col_names = c("c01", "c02", "c03", "c04", "c05", "c06", "c07", "c08", "c09", "c10"))
    temp = temp %>% 
      gather(key = "column", value = "species") %>% 
      mutate(row = rep(c("r01", "r02", "r03", "r04", "r05", "r06", "r07", "r08", "r09", "r10", "r11", "r12", "r13", "r14", "r15", "r16", "r17", "r18", "r19", "r20"), 10), plot = paste(sheet[j]), year = as.numeric(str_sub(list[i], 1, 4)), month = as.numeric(str_sub(list[i], 5, 6)))
    
    if(nrow(temp) != 200){
      warning("警告！")
    }else{
      temp2 = rbind(temp2, temp)
    }
  }
  df = rbind(df, temp2)
}

# データ数の確認
200*length(list)*length(sheet) - nrow(df) #110000

# 出現種の確認
unique(df$species)
df[df == "砂没"] <- NA
df[df == "NoData"] <- NA
df[df == "No Data"] <- NA
df[df == "nodata"] <- NA
# df[df == "死イワフジツボ"] <- 0
df[df == "座フクロフノリ"] <- "フクロフノリ"
df[df == "座マツモ"] <- "マツモ"
df[df == "ハバノリ"] <- "セイヨウハバノリ属spp"
df[df == "ウズマキゴカイ→北海道ではスベカワウズマキゴカイ"] <- "スベカワウズマキゴカイ"
df$species = ifelse(df$species == "死イワフジツボ", 0, df$species)

head(df)
df = df %>% mutate(height = as.numeric(str_sub(row, 2, 3)))

setwd(dir_save)
save(df, file = "donan07C.Rdata")
write.csv(df, "donan07C.csv", fileEncoding = "CP932", row.names = FALSE)

head(df)
df2_2 = df %>% group_by(year, plot, height, species) %>% count()

# アバンダンス（マツモ） ------------------------------------------------------------------
df4 = df2_2 %>%
  filter(species == "マツモ") %>%
  group_by(year, plot) %>%
  summarize(sum = sum(n), .groups = "drop")

df_summary <- df4 %>%
  group_by(year) %>%
  summarise(
    mean = mean(sum, na.rm = TRUE),
    se = sd(sum, na.rm = TRUE) / sqrt(sum(!is.na(sum))),
    .groups = "drop"
  )

y_breaks <- seq(
  min(df_summary$mean, na.rm = TRUE),
  max(df_summary$mean, na.rm = TRUE),
  length.out = 4
)[2:3]

ggplot(df_summary, aes(x = year, y = mean)) +
  geom_ribbon(aes(ymin = mean - se, ymax = mean + se),
              fill = "grey70", alpha = 0.5) +
  geom_hline(yintercept = y_breaks,
             color = "red", linetype = "dashed") +
  geom_line(linewidth = 1, color = "black") +
  scale_y_continuous(labels = function(x) x / 200) +
  labs(x = "Year", y = "Freq") +
  theme_classic()
