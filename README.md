# 2024 国内电商用户行为分析

**Domestic E-commerce User Behavior Analytics**

> 基于 2024 年国内主流电商平台脱敏交易数据的多维用户画像与平台对比分析，覆盖 6 大平台 × 7 大品类 × 1,000 条交易。

---

## 项目结构

```
Domestic-Ecommerce-Analytics/
├── README.md
├── .gitignore
├── Makefile
├── analysis.R                              # 一键全流程脚本
├── data/
│   └── raw/
│       └── ecommerce_2024_raw.csv           # 原始数据集
├── src/
│   └── R/
│       ├── theme_ecom.R                    # ggplot2 主题 + 色板
│       ├── load_data.R                     # 数据加载 + 特征工程
│       ├── analyze_demographics.R          # 用户画像（性别/年龄/城市）
│       ├── analyze_platform.R             # 平台 + 品类对比
│       └── utils.R                         # 格式化 / 汇总表 / 时间趋势
├── reports/
│   └── ecommerce_analysis.Rmd              # 中文分析报告
├── output/
│   ├── figures/                            # PNG 图表
│   └── tables/                             # CSV 表格
└── docs/
    ├── data_dictionary.md
    └── methodology.md
```

---

## 快速开始

```bash
# 一键运行全流程
Rscript analysis.R

# 或渲染 HTML 报告
Rscript -e "rmarkdown::render('reports/ecommerce_analysis.Rmd')"
```

### 依赖包

```r
install.packages(c("tidyverse","ggplot2","dplyr","cowplot","gridExtra",
                    "knitr","kableExtra","scales","MASS","maps","mapproj"))
```

---

## 数据画像

| 维度 | 概况 |
|------|------|
| 平台 | 拼多多(180), 1688(178), 天猫(164), 淘宝(162), 苏宁(160), 京东(156) |
| 品类 | 家居(157), 美妆(154), 电子产品(143), 玩具(143), 服装(140), 书籍(136), 运动(127) |
| 城市 | 上海(104), 重庆(102), 苏州(90)... 覆盖 20+ 城市 |
| 性别 | 男 50.7% / 女 49.3% |
| 年龄 | 18-65 全覆盖，中位数 41 岁 |
| 时间 | 2024-01-01 ~ 2024-12-31 |

---

## 分析模块

| # | 模块 | 方法 |
|---|------|------|
| 1 | 数据概览 | 描述统计 + 关键指标 |
| 2 | 用户画像 | 性别/年龄分布 + 城市排名 + 品类×性别热力图 |
| 3 | 平台对比 | 交易量/额/客单价三维对比 + 平台×品类交叉 |
| 4 | 品类分析 | 交易额排名 + 单价箱线图 |
| 5 | 时间序列分析 | 月度交易额/订单量趋势 + 时段分布 |
| 6 | 统计建模 | Logistic Regression + stepAIC |

---

## 核心结论

1. **京东 × 电子产品 = 高价值阵地** — 客单价最高 (¥6,011)，电子品类交易额 ¥172 万
2. **女性 × 美妆是精准营销黄金组合** — 女性在美妆品类占比 57%
3. **新一线城市是增长引擎** — 重庆(102单)接近上海(104单)
4. **复购率仅 5% — 用户留存是最大短板** — 首单后 7 天推送 + 会员积分体系
5. **拼多多走量，京东/天猫走高客单** — 按品类×平台矩阵分层运营
