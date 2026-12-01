
# Taiwan Earthquake Event Explorer

一個以 R Shiny 打造的地震資料探索介面，視覺化 2010 年至 2026 年間台灣地區的地震事件，讓使用者能依深度、規模與時間篩選事件，並得知其 Strike, Dip, Slip 以及震源機制 (Focal Mechanism)，透過互動式地圖與統計圖表觀察時空分布特徵。

- **Live App:** https://01a2302f-b4f9-d26b-89ed-7430e2baa09d.share.connect.posit.cloud/
## 功能特色

### Spatial Distribution
- 互動式地圖，以顏色標示地震深度 (0–315 km)，圓點大小對應地震規模 (ML4–ML8)
- 即時統計卡片：事件總數、最大規模、平均深度
- 可用側邊欄篩選器依**深度**、**規模**、**日期區間**動態更新地圖
- 滑鼠移至地震事件上會有詳細資料，點擊事件可觀看 Strike, Dip, Slip 以及震源機制

### Statistical Analysis
- **Temporal Trends**：按月份呈現各年度 (2010~2026) 地震事件數量趨勢
- **Magnitude vs Depth**：規模與深度的分布，依年度分色比較

### 名詞解釋
<img width="697" height="410" alt="圖片" src="https://github.com/user-attachments/assets/632dfa2b-072b-4460-8b65-45d4a3768a91" />

**圖解 Strike（走向）、Dip（傾角）、Slip（滑移角）之間的關係**
- 走向 (Strike)： 斷層面與水平面之交線，其與正北之交角為走向，以順時針方向為正
- 傾角 (Dip)： 斷層面與水平面的夾角，表示斷層面傾斜的程度
- 滑移角 (Slip or Rake)： 上盤在斷層面上的滑移方向與走向間的夾角，以逆時針方向為正

<img width="749" height="628" alt="圖片" src="https://github.com/user-attachments/assets/68b53284-8a47-463b-957a-4461ed4df116" />

**圖解震源機制 (Focal Mechanism) 與斷層型態的關係**
- 在三維空間的錯動中，破裂會形成四個區域：包含兩個壓縮區與兩個拉張區。一般會將三維空間的資訊以下半球投影的方式投影在圓上，斷層面與輔助面會被投影成弧線，藉由區分出壓縮區與拉張區，可直觀了解斷層的類型，以及斷層在地震發生時的錯動情形。

（資料及圖片來源：中央氣象署地震測報中心）

## 資料篩選器

- **Depth (km)**：0–315 km，可調整範圍滑桿（最小單位：1km）
- **Magnitude (ML)**：4–8，可調整範圍滑桿（最小單位：0.1）
- **Select Date**：自訂查詢日期區間

## 資料來源

Autobats Earthquake Catalog

## 作者

Tai-Chia Chiu

