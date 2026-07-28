# NOAA Storm Database 项目中文业务教学讲解

这份作业研究的是美国 NOAA Storm Database，也就是美国严重天气事件数据库。作业表面上是在回答两个问题：哪些天气事件最伤害人口健康，哪些天气事件造成最大经济损失。但从真实业务角度看，这其实是一套典型的公共风险分析流程，可以迁移到政府应急管理、城市基础设施规划、保险定价、灾害救助资源分配、供应链风险管理等场景。

下面按照作业要求的顺序，一步一步讲解完整流程。

## 1. 业务问题定义

作业要求回答两个核心问题：

1. 在美国，哪些天气事件类型对人口健康最有害？
2. 在美国，哪些天气事件类型造成的经济后果最大？

这里的业务对象可以想象成一位政府或城市管理者。他不只是想知道“发生了什么天气”，而是想知道“有限资源应该优先关注哪些风险”。因此，分析必须把原始天气记录转成可比较的指标。

人口健康方面，我们使用：

```text
health impact = fatalities + injuries
```

也就是死亡人数加受伤人数。

经济影响方面，我们使用：

```text
economic damage = property damage + crop damage
```

也就是财产损失加农作物损失。

真实业务里，这一步叫“指标定义”。如果指标定义不清楚，后面图表再漂亮也没有决策价值。

## 2. 从原始数据开始读取

作业明确要求分析必须从原始 `.csv.bz2` 文件开始，不能提前在外部清洗好数据后再读入。

R 代码逻辑是：

```r
data_file <- "repdata_data_StormData.csv.bz2"
data_url <- "https://d396qusza40orc.cloudfront.net/repdata%2Fdata%2FStormData.csv.bz2"

if (!file.exists(data_file)) {
  download.file(data_url, data_file, method = "curl")
}

storm <- read.csv(bzfile(data_file), stringsAsFactors = FALSE)
```

这段代码做了三件事：

- 如果本地没有数据，就自动从课程链接下载。
- 使用 `bzfile()` 直接读取压缩文件。
- 用 `read.csv()` 把原始 CSV 读入 R。

真实业务逻辑：

在企业或政府数据项目中，要尽量保留“从原始数据到最终结论”的完整链路。这样别人才能复查你是否做了不合理的人工修改，也能在数据更新后重新运行同一套分析。

## 3. 选择分析所需字段

原始 Storm 数据有很多字段，但本项目只需要一部分：

- `EVTYPE`：天气事件类型
- `FATALITIES`：死亡人数
- `INJURIES`：受伤人数
- `PROPDMG`：财产损失数值
- `PROPDMGEXP`：财产损失单位或指数
- `CROPDMG`：农作物损失数值
- `CROPDMGEXP`：农作物损失单位或指数

代码逻辑：

```r
storm_selected <- storm %>%
  select(EVTYPE, FATALITIES, INJURIES, PROPDMG, PROPDMGEXP, CROPDMG, CROPDMGEXP) %>%
  mutate(
    event_type = toupper(trimws(EVTYPE)),
    health_impact = FATALITIES + INJURIES
  )
```

这里做了两个重要处理：

1. `toupper(trimws(EVTYPE))`：把事件类型去掉前后空格，并统一转成大写。
2. `health_impact = FATALITIES + INJURIES`：构造人口健康影响指标。

为什么要统一事件名称？

因为真实数据经常不干净。同一个类别可能被写成 `flood`、`FLOOD`、` FLOOD `。如果不统一，系统会把它们当成不同事件，导致汇总结果错误。

真实业务里，这叫“维度标准化”。比如客户行业、城市名称、产品品类、故障类型都常常需要类似处理。

## 4. 经济损失单位转换

这是本作业最容易出错的地方。

NOAA 数据里的经济损失不是直接给完整美元金额，而是拆成两部分：

```text
PROPDMG + PROPDMGEXP
CROPDMG + CROPDMGEXP
```

例如：

```text
PROPDMG = 2.5
PROPDMGEXP = K
```

表示 2.5 千美元，也就是 2500 美元。

本项目使用的转换逻辑：

```r
damage_multiplier <- function(exp_code) {
  code <- toupper(trimws(as.character(exp_code)))
  code[is.na(code)] <- ""
  
  multiplier <- rep(1, length(code))
  multiplier[code == "H"] <- 1e2
  multiplier[code == "K"] <- 1e3
  multiplier[code == "M"] <- 1e6
  multiplier[code == "B"] <- 1e9
  
  numeric_code <- suppressWarnings(as.numeric(code))
  has_numeric_code <- !is.na(numeric_code)
  multiplier[has_numeric_code] <- 10 ^ numeric_code[has_numeric_code]
  
  multiplier
}
```

主要单位解释：

- `H`：hundreds，百
- `K`：thousands，千
- `M`：millions，百万
- `B`：billions，十亿
- 数字编码：按 10 的指数处理，例如 `3` 表示 `10^3`
- 空值、未知符号：按 1 处理

然后计算：

```r
storm_processed <- storm_selected %>%
  mutate(
    property_damage = PROPDMG * damage_multiplier(PROPDMGEXP),
    crop_damage = CROPDMG * damage_multiplier(CROPDMGEXP),
    economic_damage = property_damage + crop_damage
  )
```

真实业务意义：

这一步类似财务数据中的“单位统一”。如果有些数据是元，有些是千元，有些是百万元，必须统一后才能比较。否则一个 `100M` 可能被错误当成 100，而不是 100,000,000。

在保险、财政预算、灾害评估、供应链损失分析中，单位转换是非常关键的质量控制步骤。

## 5. 按事件类型汇总人口健康影响

为了回答第一个问题，需要按事件类型分组，然后汇总死亡和受伤人数。

代码逻辑：

```r
health_by_event <- storm_processed %>%
  group_by(event_type) %>%
  summarise(
    fatalities = sum(FATALITIES, na.rm = TRUE),
    injuries = sum(INJURIES, na.rm = TRUE),
    health_impact = sum(health_impact, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(health_impact))
```

这一步的业务逻辑是：

1. 把所有相同事件类型放在一起。
2. 计算总死亡人数。
3. 计算总受伤人数。
4. 把死亡和受伤加起来，得到总体人口健康影响。
5. 从高到低排序。

作业结论：

```text
Tornadoes are the most harmful event type for population health.
```

中文解释：

龙卷风是对人口健康影响最大的天气事件类型，因为它造成的死亡和受伤总数最高。

真实业务解读：

如果政府要优先减少人员伤亡，龙卷风相关的预警系统、避难所、应急通信、社区教育和救援响应能力应当是重点关注方向。

## 6. 按事件类型汇总经济影响

第二个问题需要按事件类型汇总财产损失和农作物损失。

代码逻辑：

```r
economic_by_event <- storm_processed %>%
  group_by(event_type) %>%
  summarise(
    property_damage = sum(property_damage, na.rm = TRUE),
    crop_damage = sum(crop_damage, na.rm = TRUE),
    economic_damage = sum(economic_damage, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(economic_damage))
```

作业结论：

```text
Floods have the greatest economic consequences.
```

中文解释：

从财产损失加农作物损失来看，洪水造成的经济损失最高。飓风、风暴潮等事件也属于经济损失非常高的类型。

真实业务解读：

如果城市管理者的目标是降低经济损失，那么重点不一定和人口伤亡完全相同。相比只关注龙卷风，经济维度更需要关注洪水管理、排水系统、河道治理、防洪基础设施、土地使用规划和沿海区域风险控制。

这说明同一份数据可以服务不同决策目标：

- 保护生命安全：重点看 fatalities 和 injuries
- 降低经济损失：重点看 property damage 和 crop damage
- 保险定价：可能还要看地区、频率、单次损失规模
- 城市规划：可能还要看基础设施和人口密度

## 7. 图表设计逻辑

本作业要求至少一张图，最多三张图。本项目用了两张图：

1. Top weather events by population health impact
2. Top weather events by economic damage

为什么使用横向柱状图？

因为事件类型名称比较长，横向柱状图比竖向柱状图更容易阅读。真实业务报告中，可读性比炫技更重要。管理者通常需要快速看出排名，不希望被复杂图形干扰。

图表 caption 的作用：

caption 不只是标题，而是告诉读者这张图要表达的主要结论。例如：

```text
Figure 1. Tornadoes produce the largest combined number of fatalities and injuries in the NOAA Storm Database.
```

好的 caption 应该让读者即使不读正文，也能理解图的核心信息。

## 8. 报告结构为什么这样安排

英文提交文档采用如下结构：

1. Title
2. Synopsis
3. Data Processing
4. Results

这是非常标准的可复现分析报告结构。

`Synopsis` 的作用是给忙碌的读者一个快速摘要。真实业务中，领导或客户可能只看前 30 秒，所以开头必须说清楚数据、方法和结论。

`Data Processing` 的作用是证明分析是从原始数据开始、处理步骤透明、结果可以复现。

`Results` 的作用是展示最终答案，不再沉迷于代码细节，而是把结论翻译成可理解的业务语言。

## 9. 本项目的最终核心结果

本项目回答了作业的两个问题：

### 哪些事件对人口健康最有害？

答案：

```text
Tornadoes
```

原因：

龙卷风造成的死亡人数和受伤人数总和最高。

### 哪些事件造成最大经济后果？

答案：

```text
Floods
```

原因：

洪水造成的财产损失和农作物损失总和最高。

## 10. 未来真实项目中的可迁移方法

以后你遇到类似项目，可以直接套用这套流程：

1. 明确业务问题：到底要优化生命安全、经济损失、效率还是成本？
2. 定义指标：把抽象问题转成可计算字段。
3. 从原始数据开始：保证可复现。
4. 检查字段含义：尤其注意单位、编码和缺失值。
5. 做必要清洗：例如统一大小写、去空格、转换单位。
6. 分组汇总：按事件类型、地区、时间或用户群体聚合。
7. 排名比较：找出最值得关注的类别。
8. 可视化：用简单清晰的图表达排序和差异。
9. 写业务解释：不要只说数字，要解释数字对决策意味着什么。
10. 保存代码和报告：用 GitHub 或其他版本控制工具记录最终版本。

这份作业真正训练的是“从原始数据到可解释业务结论”的能力。真实工作里，数据分析师的价值不只是会写 R 代码，而是能把混乱数据整理成管理者可以行动的判断。

## 11. 提交材料说明

本项目仓库中应包含：

- `Storm_Analysis.Rmd`：英文作业主报告源文件
- `Storm_Analysis.md`：由 R Markdown 渲染出的 Markdown 文件
- `Storm_Analysis.html`：HTML 版本报告
- `Storm_Analysis.pdf`：如果环境支持，则作为可上传 PDF 版本
- `Storm_Project_Business_Walkthrough_zh.md`：中文业务教学讲解
- `figure/`：报告图表
- `repdata_data_StormData.csv.bz2`：原始数据文件

课程平台如果要求 RPubs URL，可以使用 RStudio 手动发布 `Storm_Analysis.html` 到 RPubs。如果无法使用 RPubs，可以上传生成的 PDF 文件。
