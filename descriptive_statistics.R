# 加载必要的包
library(dplyr)
library(ggplot2)

# 假设cardata是你的数据框，包含type, weight, power_hp, year等列
# 确保 'weight' 和 'power_hp' 列是数值型
cardata$weight <- as.numeric(cardata$weight)
cardata$power_hp <- as.numeric(cardata$power_hp)

# 检查是否存在NA或非数值数据
cardata <- cardata %>%
  filter(!is.na(weight) & !is.na(power_hp))  # 删除含有NA的行

# 1. 按年份和动力总成类型进行分组，并计算质量和功率的描述性统计
desc_stats_year <- cardata %>%
  filter(type %in% c("Diesel", "Petrol", "Electric")) %>%  # 只选择Diesel, Petrol, Electric类型
  group_by(year, type) %>%  # 按年份和类型分组
  summarise(
    weight_mean = mean(weight, na.rm = TRUE),
    weight_sd = sd(weight, na.rm = TRUE),
    weight_min = min(weight, na.rm = TRUE),
    weight_max = max(weight, na.rm = TRUE),
    power_hp_mean = mean(power_hp, na.rm = TRUE),
    power_hp_sd = sd(power_hp, na.rm = TRUE),
    power_hp_min = min(power_hp, na.rm = TRUE),
    power_hp_max = max(power_hp, na.rm = TRUE),
    correlation_weight_power = cor(weight, power_hp, use = "complete.obs"),  # 计算质量和功率之间的相关性
    count = n()
    , .groups = "drop")  # 防止按年份进行分组输出

# 2. 显示按年份和类型的描述性统计结果
print(desc_stats_year)

# 3. 可视化：绘制每年和每种动力总成类型的质量与功率演变
# 质量随年份的变化
ggplot(desc_stats_year, aes(x = year, y = weight_mean, color = type, group = type)) +
  geom_line() +
  labs(title = "Mass Evolution by Powertrain Type Over Time", y = "Average Weight", x = "Year") +
  scale_color_manual(values = c("Petrol" = "#7294D4", "Diesel" = "#F98400", "Electric" = "#00A08A")) +
  theme_minimal()

# 功率随年份的变化，显示为power而不是power_hp
ggplot(desc_stats_year, aes(x = year, y = power_hp_mean, color = type, group = type)) +
  geom_line() +
  labs(title = "Power Evolution by Powertrain Type Over Time", y = "Average Power (HP)", x = "Year") +
  scale_color_manual(values = c("Petrol" = "#7294D4", "Diesel" = "#F98400", "Electric" = "#00A08A")) +
  theme_minimal() +
  scale_y_continuous(name = "Average Power (HP)") +  # 显示为"Power"而非"power_hp"
  theme(axis.title.y = element_text(size = 12, face = "bold"))

# 4. 导出为CSV文件
write.csv(desc_stats_year, "descriptive_statistics_by_year.csv", row.names = FALSE)

# 5. 完成描述性统计和可视化后，你可以查看并保存图表







# 检查是否存在NA或者非数值数据
cardata <- cardata %>%
  filter(!is.na(weight) & !is.na(power_hp))  # 删除含有NA的行

# 1. 描述性统计分析：只包含Diesel、Petrol和Electric类型的数据
desc_stats <- cardata %>%
  filter(type %in% c("Diesel", "Petrol", "Electric")) %>%  # 筛选出Diesel, Petrol, Electric类型
  group_by(type) %>%
  summarise(
    weight_mean = mean(weight, na.rm = TRUE),
    weight_sd = sd(weight, na.rm = TRUE),
    weight_min = min(weight, na.rm = TRUE),
    weight_max = max(weight, na.rm = TRUE),
    power_hp_mean = mean(power_hp, na.rm = TRUE),
    power_hp_sd = sd(power_hp, na.rm = TRUE),
    power_hp_min = min(power_hp, na.rm = TRUE),
    power_hp_max = max(power_hp, na.rm = TRUE),
    count = n()
  )

# 2. 显示结果
print(desc_stats)

# 3. 可视化：绘制每种类型的质量与功率的箱线图，比较不同动力总成的质量与功率分布
ggplot(cardata %>% filter(type %in% c("Diesel", "Petrol", "Electric")), aes(x = type, y = weight, fill = type)) +
  geom_boxplot() +
  labs(title = "Boxplot of Weight by Powertrain Type", y = "Weight", x = "Powertrain Type") +
  theme_minimal()

ggplot(cardata %>% filter(type %in% c("Diesel", "Petrol", "Electric")), aes(x = type, y = power_hp, fill = type)) +
  geom_boxplot() +
  labs(title = "Boxplot of Power by Powertrain Type", y = "Power (HP)", x = "Powertrain Type") +
  theme_minimal()











# 加载必要的包
library(dplyr)

# 假设cardata是你的数据框，包含type, weight, power_hp, year等列
# 确保 'weight' 和 'power_hp' 列是数值型
cardata$weight <- as.numeric(cardata$weight)
cardata$power_hp <- as.numeric(cardata$power_hp)

# 检查是否存在NA或非数值数据
cardata <- cardata %>%
  filter(!is.na(weight) & !is.na(power_hp))  # 删除含有NA的行


# 1. 按年份和动力总成类型进行分组，并计算质量和功率的描述性统计
desc_stats_year <- cardata %>%
  filter(type %in% c("Diesel", "Petrol", "Electric")) %>%  # 只选择Diesel, Petrol, Electric类型
  group_by(year, type) %>%  # 按年份和类型分组
  summarise(
    weight_mean = mean(weight, na.rm = TRUE),
    weight_sd = sd(weight, na.rm = TRUE),
    weight_min = min(weight, na.rm = TRUE),
    weight_max = max(weight, na.rm = TRUE),
    power_hp_mean = mean(power_hp, na.rm = TRUE),
    power_hp_sd = sd(power_hp, na.rm = TRUE),
    power_hp_min = min(power_hp, na.rm = TRUE),
    power_hp_max = max(power_hp, na.rm = TRUE),
    count = n()
    , .groups = "drop")  # 防止按年份进行分组输出

# 2. 导出为CSV文件
write.csv(desc_stats_year, "descriptive_statistics_with_power_and_weight.csv", row.names = FALSE)

# 3. 显示按年份和类型的描述性统计结果
print(desc_stats_year)

