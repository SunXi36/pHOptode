# pHOptode: Planar Optode pH Image Analysis Toolkit

**平面光极pH高分辨率成像处理系统 — R包 v1.1**

## 简介

pHOptode 是一个用于处理平面光极（Planar Optode）荧光图像的完整 R 工具包。它提供交互式 Shiny 图形界面，实现从原始多通道荧光图像到 pH 二维分布图，再到点和线数据提取的完整工作流。

## 功能

1. **图像加载与裁剪** — 加载 JPG/PNG/TIF 多通道荧光图像，选择指示通道（通常 Green=2，荧光素类）和参比通道（通常 Red=3，Ru(dpp)类），设置分辨率（像素→mm），**拖拽裁剪校准曲线区域**。
2. **校准曲线构建** — **表格式输入**：先输入一系列已知pH值（逗号分隔或一行一个），自动生成校准表，然后在Ratio图上**按低pH到高pH依次点击各校准点**，荧光强度（指示通道、参比通道、Ratio）自动按序填入。支持单/双Boltzmann Sigmoid拟合，实时显示R²和拟合曲线。
3. **样品pH分布图计算** — **加载独立的样品荧光图像**（与校准图像相同通道配置），可裁剪样品感兴趣区域。使用Tab 2的校准参数计算样品全图pH分布。支持旋转（0°/90°/180°/270°）、矩形裁剪、colorbar 调节（最小值/最大值/颜色方案/反转）。可导出为GeoTIFF。
4. **点取值** — 在 pH 图上点击取值，实时列表显示 pH 值，支持设置取值半径（mm），可导出 CSV。
5. **线取剖面** — 在 pH 图上点击绘制折线，设置采样间隔和总长度，提取沿线 pH 分布，生成距离-pH 散点图和数据表，可导出 CSV。

## 工作流程

```
Tab 1: 加载校准图像 → 选择通道 → 设定分辨率 → 拖拽裁剪校准曲线区域
    ↓
Tab 2: 输入pH序列表 → 生成校准表 → 依次点击图像取强度 → Sigmoid拟合
    ↓
Tab 3: 加载样品图像 → 裁剪感兴趣区域 → 计算pH分布图 → 旋转/裁剪 → 调节colorbar → 导出
    ↓
Tab 4: 点取值（点击取点→实时列表→导出CSV）
Tab 5: 线取剖面（画折线→提取→散点图+表格→导出CSV）+ 十字垂向剖面
```

## 安装

```r
devtools::install("path/to/pHOptode")
```

## 使用

```r
library(pHOptode)
run_pHOptode()
```

## 公式

**单Sigmoid:**
```
y = m2 + (m1 - m2) / (1 + exp((pH - pKa) / b))
```

**pH反算:**
```
pH = pKa + b * ln((m1 - R) / (R - m2) - 1)
```

## 作者

**孙曦、王攀磊、王志远** — 云南省农业科学院 — sunxi_36@163.com

## 引用

Xi Sun, Panlei Wang, Zhiyuan Wang. (2026). pHOptode: Planar Optode pH Image Analysis Toolkit. R package version 1.0.0. https://github.com/SunXi36/pHOptode

## 许可证

MIT
