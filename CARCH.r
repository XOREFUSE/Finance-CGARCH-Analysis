library(rugarch)


#### 读数据

data <- read.csv("/Users/xo/Documents/R/金融统计论文/Tencent returns.csv")
log_return <- data$log_return

#### 数据预处理

returns <- log_return * 100

#### 删除 NA

returns <- na.omit(returns)
spec_cgarch <- ugarchspec(

  variance.model = list(
    model = "csGARCH",
    garchOrder = c(1,1)
  ),

  mean.model = list(
    armaOrder = c(0,0),
    include.mean = TRUE
  ),

#### normal distribution 改为 t distribution
  
  distribution.model = "std"

)

#### 拟合 CGARCH 模型

fit_cgarch <- ugarchfit(

  spec = spec_cgarch,
  data = returns

)

#### 输出

show(fit_cgarch)

#### 提取总条件波动率

sigma_cgarch <- sigma(fit_cgarch)

#### 总条件方差
variance_total <- sigma_cgarch^2

#### 长期 component

permanent <- fit_cgarch@fit$q

#### 转数值

permanent <- as.numeric(permanent)

#### 短期 component

variance_total <- as.numeric(variance_total)

# 保证长度一致
min_length <- min(length(variance_total), length(permanent))

variance_total <- variance_total[1:min_length]
permanent <- permanent[1:min_length]

# 短期波动 component
transitory <- variance_total - permanent

#### 检查数据（可选）

print(head(permanent))
print(head(transitory))

#### 长期波动图

# 重置图形设备

# 使用更小边距
par(mar = c(4,4,2,1))
plot(
  permanent,
  type = "l",
  main = "Permanent Volatility Component",
  xlab = "Time",
  ylab = "Long-run Variance"
)

#### 短期波动图

# 单独新建图形页
plot(
  transitory,
  type = "l",
  main = "Transitory Volatility Component",
  xlab = "Time",
  ylab = "Short-run Variance"
)

#### 总波动率

# 单独新建图形页
plot(
  sigma_cgarch,
  type = "l",
  main = "Conditional Volatility from CGARCH",
  xlab = "Time",
  ylab = "Volatility"
)