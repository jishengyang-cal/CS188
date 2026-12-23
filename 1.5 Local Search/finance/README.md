# 1.5 局部搜索 · 金融案例

在本节的 `finance` 目录启动 SBCL，按顺序运行文中的表达式。

### 同一批股票，三种改进权重的方法

每个状态是 100 个非负权重，合计 1。给定收益均值向量 $\mu$ 和样本协方差矩阵 $\Sigma$，原程序实际执行的分数是

$$V(w)=0.8w^T\mu-0.2\sqrt{w^T\Sigma w}.$$

第一项奖励较高的历史日均收益，第二项扣除日波动。原仓库 README 和可执行代码对系数写法有差异。这里按 `utils.py` 的 0.2 和 `avaliar` 的计算式复现。以下分数是样本内目标值。[评分和邻居定义](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/blob/7e3291583f566eea481b24e8a7a9c72719d815eb/problemas/portfolio.py) · [数据处理](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/blob/7e3291583f566eea481b24e8a7a9c72719d815eb/utils.py#L17-L51) · [参数](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/blob/7e3291583f566eea481b24e8a7a9c72719d815eb/main.py) · [Lisp 实现](<finance-portfolio.lisp>)

1. **随机爬山与重启**。给各权重加上介于 −0.05 和 0.05 的随机扰动，负数裁到零，再除以总和。仅接受严格提分的邻居。等分不会移动，持续没有改善也无法区分局部峰、平台和已经达到全局最好。原版本独立运行 8 次，每次 5,000 步，最后比较最高分。Lisp 顺序执行这 8 次。[hillClimbing.py](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/blob/7e3291583f566eea481b24e8a7a9c72719d815eb/algoritmos/hillClimbing.py)
2. **模拟退火**。沿用同样的邻居。设候选分减当前分为 $\Delta$。分数提高就接受，否则以 $\exp(\Delta/(T+10^{-9}))$ 的概率接受。温度从 1 开始，每步乘 0.995。允许短期回撤，所以单独保存历史最佳。Lisp 用等价的对数比较避免指数下溢。[simulatedAnnealing.py](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/blob/7e3291583f566eea481b24e8a7a9c72719d815eb/algoritmos/simulatedAnnealing.py)
3. **遗传算法**。一组权重是一个个体，每只股票的权重是一个基因。种群有 30 个个体。每次抽两个不同个体比赛，分高者成为亲本。以 0.8 的概率执行单点交叉，每个权重以 0.1 的概率变异。每代整体替换，另外保存历史冠军。与课程八皇后的轮盘选择、精英留在种群中的做法有区别。[geneticAlgorithm.py](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/blob/7e3291583f566eea481b24e8a7a9c72719d815eb/algoritmos/geneticAlgorithm.py)

**数据怎么来的？** 按文件名排序读取上游 100 份 CSV 的 Close 列，按日期取交集。2018-11-21 至 2020-04-01 共 344 个共同日期。计算相邻收盘价之比减一，得到 343 组收益率。随附表首行是股票代码，第二行是均值，其后是样本协方差矩阵，分母为 342。可核对第一列 A2M 的均值 0.002005257804 和方差 0.000585376925。[公开原始 CSV](https://github.com/alberthamoui/IAI_Stock_Portfolio_Optimization/tree/7e3291583f566eea481b24e8a7a9c72719d815eb/data) · [派生统计表](<asx-moments.txt>)

### 局部束搜索为什么会同时保留多个组合？

另一个公开程序以 10 个组合为起点，每轮选出当前前 10 名，两两平均产生 45 个新组合。父代和子代进入同一候选池，下一轮重新排名。两个名额可以来自同一亲本的不同配对。经过 10 轮，程序在最后的候选池中取最高分。[beam_search 源码](https://github.com/Alijanloo/Portfolio-Optimization/blob/0f5c9f61ea959c50d3dabca120fed9ccf24bf2a7/main.py#L10-L36) · [原始评分函数](https://github.com/Alijanloo/Portfolio-Optimization/blob/0f5c9f61ea959c50d3dabca120fed9ccf24bf2a7/utils.py) · [原始样例](https://github.com/Alijanloo/Portfolio-Optimization/blob/0f5c9f61ea959c50d3dabca120fed9ccf24bf2a7/sample.txt)

这里单独使用上游 15 维样例，评分为 $w^T\mu/\sqrt{w^T M w}$。`beam-sample.txt` 来自原始文件，`beam-start.txt` 按上游 NumPy 的 `RandomState(1234567).dirichlet(ones(15), size=10)` 导出初始权重，便于跨语言核对。该样例矩阵最小特征值约为 −1.781，不满足协方差矩阵的半正定要求。因此只用它验证候选选择和评分运算，不能将分数解释为真实市场的夏普比率。Lisp 与按原公式计算的 NumPy 分数均为 0.9563177626589134。

```lisp
(load "finance-portfolio.lisp")
(allocation:check)   ; 三个澳股算法各跑一次，校验权重、复算分数，再核对束搜索
(allocation:hill)    ; 以下三个默认执行上游设定的八次独立搜索
(allocation:anneal)
(allocation:genetic)
(allocation:beam)    ; 返回分数、权重向量
(allocation:random-beam)
```

**随机局部束搜索**沿用同一个 15 维评分函数。原程序运行完普通束搜索后，继续用同一个 NumPy 随机数生成器抽取 50 个初始组合，保存在 `random-beam-start.txt`。每轮按分数保留前 15 名，每名生成 3 个子代。每项权重加标准差 0.05 的正态扰动，裁到 0 至 1 后重新归一化。因为 50 整除 15 的商是 3，第二轮起只有 45 个候选。原程序随机的是邻居生成过程，教材随机束搜索还讨论了按分数抽取后继。这里运行 100 轮，返回最后一轮的最佳组合。[原始 random_local_beam_search](https://github.com/Alijanloo/Portfolio-Optimization/blob/0f5c9f61ea959c50d3dabca120fed9ccf24bf2a7/main.py#L39-L66)

澳股算法和随机束搜索的扰动使用 SBCL 随机数生成器，具体路径和分数会变。验证条件是权重非负、合计为 1、返回分数与同一组权重重新计算的结果相符。两个项目的目标函数和输入不同，应在各自项目内部比较。
