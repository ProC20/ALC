#####计算堆积柱形图#####
# 加载必要的包
library(ggplot2)
library(dplyr)
library(tidyr)
library(tibble)
# 读取数据
df1 <- read.table("group.txt", header = TRUE, sep = "\t")  # 分组信息
df2 <- read.table("table.txt", header = TRUE, sep = "\t", row.names = 1)  # 丰度数据

# 查看数据结构
print("分组数据结构:")
print(head(df1))
print("丰度数据结构:")
print(head(df2))

# 合并分组信息和丰度数据
df_merged <- df2 %>%
  rownames_to_column("Sample") %>%
  inner_join(df1, by = c("Sample" = "names")) %>%
  select(-Sample)  # 移除样本名列

print("合并后的数据结构:")
print(head(df_merged))

# 计算每组的平均值
df_group_avg <- df_merged %>%
  group_by(group) %>%
  summarise(across(everything(), mean, na.rm = TRUE)) %>%
  ungroup()

print("每组平均值:")
print(df_group_avg)

# 转换数据格式为长格式
df_long <- df_group_avg %>%
  pivot_longer(
    cols = -group,
    names_to = "Species", 
    values_to = "Abundance",
    values_transform = list(Abundance = as.numeric)
  ) %>%
  rename(Sample_Group = group)

print("长格式数据:")
print(head(df_long))

# 筛选前20个丰度最高的菌种
top_species <- df_long %>%
  group_by(Species) %>%
  summarise(total_abundance = sum(Abundance, na.rm = TRUE)) %>%
  arrange(desc(total_abundance)) %>%
  slice_head(n = 20) %>%
  pull(Species)

print(paste("前20个丰度最高的菌种:", paste(top_species, collapse = ", ")))

# 过滤数据，只保留前20个菌种，其他的归为"Other"
df_filtered <- df_long %>%
  mutate(Species_filtered = ifelse(Species %in% top_species, Species, "Other")) %>%
  group_by(Sample_Group, Species_filtered) %>%
  summarise(Abundance = sum(Abundance, na.rm = TRUE), .groups = "drop")

print("过滤后的数据:")
print(head(df_filtered))

# 计算百分比
df_percent <- df_filtered %>%
  group_by(Sample_Group) %>%
  mutate(Total_Abundance = sum(Abundance, na.rm = TRUE),
         Percent = ifelse(Total_Abundance > 0, Abundance / Total_Abundance * 100, 0)) %>%
  ungroup()

print("百分比数据:")
print(head(df_percent))

# 设置样本组的顺序
desired_order <- c("D0", "D1", "D3", "D7", "D14", "D21")
df_percent$Sample_Group <- factor(df_percent$Sample_Group, levels = desired_order)

# 使用RColorBrewer调色板
library(RColorBrewer)

# 创建自定义颜色palette
species_count <- length(unique(df_filtered$Species_filtered))
color_palette <- colorRampPalette(brewer.pal(9, "Set1"))(species_count)

# 绘制堆积柱形图
p <- ggplot(df_percent, aes(x = Sample_Group, y = Percent, fill = Species_filtered)) +
  geom_col(position = "stack", color = "white", linewidth = 0) +
  labs(title = "",
       x = "",
       y = "Relative abundance (%)",
       fill = "Genus") +
  scale_fill_manual(values = color_palette) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10),  # 横轴标签水平显示
    axis.text.y = element_text(size = 10),
    axis.title.y = element_text(size = 12),
    legend.position = "right",
    legend.direction = "vertical",
    legend.text = element_text(size = 8, face = "italic"),  # 使用斜体显示属名
    legend.key.size = unit(0.4, "cm"),
    legend.key.height = unit(0.5, "cm"),  # 增加图例项高度
    legend.title = element_text(size = 10, face = "bold"),
    panel.grid.major = element_blank(),  # 移除主要网格线
    panel.grid.minor = element_blank(),   # 移除次要网格线
    panel.border = element_rect(color = "black", fill = NA, size = 0.5)
  ) +
  guides(fill = guide_legend(ncol = 1, byrow = TRUE))  # 确保图例排成一列

print(p)

# 保存图片
ggsave("microbial_community_group_avg.png", p, width = 10, height = 8, dpi = 300)
ggsave("microbial_community_group_avg.pdf", p, width = 10, height = 8)

# 保存处理后的数据
write.csv(df_group_avg, "group_average_data.csv", row.names = FALSE)
write.csv(df_percent, "group_percent_data.csv", row.names = FALSE)

print("数据处理和绘图完成！")

