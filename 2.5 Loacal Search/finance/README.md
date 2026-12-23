# 2.5 局部搜索 · 一份金融问卷能靠改一个字段修好吗？

原文测试 e1 固定了客户的高风险意愿和最高收益档，只剩投资期限可选。论文案例指出 CR2 与 CR3 共同导致无解，并给出移除 CR3 的对照。这里保留两项客户要求，逐一核对原规则与原文对照。撤去规则只作用于当前函数调用。[Felfernig 等，例 4 和 e1，第 8 页](https://web-ainf.aau.at/pub/jannach/files/BookChapter_RS-Handbook-2010.pdf#page=8) · [中文规则表](<../../2.3 Filtering/finance/README.md>)

## 1. 先把每个完整状态的冲突算清楚

局部搜索从一份填完的问卷出发。状态由期限、风险意愿、收益档三个字段组成。每违反一条有效规则计一次冲突，搜索目标是降到 0。下面是用原文规则穷举 e1 的全部可能性。

| 期限 | 原规则中违反哪一条 | 原冲突数 | 按原文去掉 CR3 后 |
|---|---|---:|---:|
| 短期 | CR2 要求高风险对应长期 | 1 | 1 |
| 中期 | CR2 要求高风险对应长期 | 1 | 1 |
| 长期 | CR3 把长期限制在中间两档 | 1 | 0 |

这三个状态形成一个等分平台。把短期改为长期能消除 CR2 的冲突，却同时引入 CR3 的冲突。2.3 的 AC-3 通过空域证明这个分支无解。这里可以凭上表证明，因为只有三种期限且已全部检查。单凭随机搜索跑满 100 步无法得到这个证明。

## 2. 四种方法在平台上会做什么？

下面的算法来自 CS188，金融领域的变量和约束来自例 4。冲突数、适应度和随机运行轨迹是用教材方法对原文数据做的计算。原作者给出的核对点是 e1 无解，以及移除 CR3 后恢复可行性。[CS188 局部搜索](https://inst.eecs.berkeley.edu/~cs188/textbook/csp/local-search.html) · [Minton 等，最少冲突法原论文](https://web.cecs.pdx.edu/~bart/cs510cs/papers/minton-johnston-mincfl.pdf)

| 方法 | 本例的选择规则 | 保留 CR3 的 e1 |
|---|---|---|
| 最少冲突法 | 从违反规则的可变字段中抽一个，试遍它的值，并列时随机选 | 三种期限都得 1 分，可能留在原地，也可能平移 |
| 严格爬山 | 比较所有单字段改动，只接受冲突更少的状态 | 无严格改善，立即返回 `:STUCK` |
| 模拟退火 | 冲突不增就移动，增加时按温度决定 | 三种期限等分，移动都能接受，仍找不到 0 |
| 遗传算法 | 满足的规则数作为抽取亲本的权重，单点交叉，再按概率改变一个可变字段 | 两项固定，只有期限能变化。交叉也无法突破 1 对冲突的下界 |

去掉 CR3 后，最少冲突法从短期或中期出发只需一步就会选长期。如果随机初态已是长期，则步数为 0。传入 `:e1 nil` 可用原文例 4 的完整域运行，三项都可改变。这时能观察到多个字段的选择、交叉和变异。

## 3. 在 SBCL 中逐项复现

在本节 `finance` 目录加载 [finance-local.lisp](./finance-local.lisp)。它自动加载 2.3 的同一套金融规则。先核对两个确定性结果，再观察随机搜索。

```lisp
(load "finance-local.lisp")
(fin-local:term-costs)                   ; ((:SHORT 1) (:MEDIUM 1) (:LONG 1))
(fin-local:term-costs :drop-cr3 t)       ; ((:SHORT 1) (:MEDIUM 1) (:LONG 0))
(fin-local:run :hill)                    ; 无法改善，返回 :STUCK
(fin-local:run :min-conflicts :drop-cr3 t :trace t)
(fin-local:run :anneal :e1 nil :trace t)
(fin-local:genetic :e1 nil)
(fin-local:demo)
```

`run` 和 `genetic` 的三个返回值依次为当前问卷、停止原因、步数或代数。`:SOLVED` 表示每条有效规则都满足，`:STUCK` 表示没有可以按当前规则继续改善的动作，`:LIMIT` 表示用完搜索额度。温度、代数等取本节四皇后练习的默认值，随机路径可能不同。

## 4. 延伸阅读：金融论文中实际使用的退火与遗传算法

Chang、Meade、Beasley 与 Sharaiha（2000）把模拟退火和遗传算法用于限制持股数量与单项权重的投资组合优化。它要求组合权重满足约束，还要权衡风险和收益。这里的问卷问题只要求满足五条规则，因而可以直接用冲突数打分。想对照股票权重的代码，可看 1.5 的公开实现。两者使用的目标和数据不同，1.5 的输出不能作为该论文的复现实验。[论文作者页](https://people.brunel.ac.uk/~mastjjb/jeb/port.html) · [1.5 股票组合实现](<../../1.5 Local Search/finance/finance-portfolio.lisp>)
