# 1.3 无信息搜索 · 金融案例

在本节的 `finance` 目录启动 SBCL，按顺序运行文中的表达式。

### 找零时，先找到的方案一定最省硬币吗？

原题第 5 组要凑出 6，面额是 1、3、4。**状态**是还缺多少钱，**动作**是选一枚，**路径**是已选的硬币序列，**成本**是已经用了多少枚。第 3 组要用 5、10 凑 7，提供了一组可核对的无解输入。[试题第 5–10 行](https://github.com/anagh555i/Coin_Change/blob/df680570bb9ac14be9b48f0b310e8729f4383ff1/EdgeTestCases.txt#L5-L10) · [原始 C++ 实现](https://github.com/anagh555i/Coin_Change/tree/df680570bb9ac14be9b48f0b310e8729f4383ff1/UNinformed%20_search) · [Lisp 实现](<finance-search.lisp>)

| 概念 | 观察原题中的步骤 | 可以保证什么 |
|---|---|---|
| DFS 深度优先 | 依次压入 1、3、4，栈顶先取 4，先找到 4+1+1。源码继续找，还能得到 3+3 | 面额为正使余款严格下降。这棵有限树穷尽后能找到最少枚数，首个解则可能更长 |
| BFS 广度优先 | 队列先检查所有一枚方案，再检查两枚方案。首次发现相同余款就登记 | 每条边都花一枚，所以最浅解也是最少枚数解 |
| IDDFS 迭代加深 | 限制最多用 0、1、2 枚，分别运行深度受限搜索 | 首次成功的深度为 2。重复检查浅层换取较小的搜索栈 |
| 树搜索与图搜索 | 先拿 1 再拿 3 和先拿 3 再拿 1 都余 2。DFS 枚举路径，BFS 合并相同余款 | 只有未来选择完全由余款决定时，这样合并才足够 |

```lisp
(load "finance-search.lisp")
(cash-search:coins :dfs)             ; 两个返回值，最少枚数和硬币列表
(cash-search:coins :bfs)             ; 2，(3 3)
(cash-search:deepen)                 ; 2
(cash-search:coins :bfs 7 '(5 10))   ; -1，NIL
(cash-search:check)
```

### UCS 一致代价搜索与外汇换算

公开兑换程序的默认输入为 1,000 PKR 换 USD。每条有向边带一个汇率 $r$，连续兑换要连乘。源码把边成本写为 $-\log r$，于是整条路径的累计成本为 $-\log(\prod r)$。UCS 按累计成本从小到大取出节点。Lisp 用稳定排序模拟小型优先队列，复现原程序出队后关闭状态的逻辑。[原始汇率与 UCS](https://github.com/24fa-040-se-cloud/intelligent-currency-agent/blob/2d302a1a141ecea456c54950a26ece9a9eadafd4/main.py#L32-L142) · [原始输入](https://github.com/24fa-040-se-cloud/intelligent-currency-agent/blob/2d302a1a141ecea456c54950a26ece9a9eadafd4/main.py#L426-L456)

```lisp
(cash-search:exchange)  ; (:PKR :CNY :JPY :USD)，约 3.60594
```

沿这条路径核算，$1000\times0.026\times20.7\times0.0067=3.60594$。这里有一个重要的适用条件。CNY → JPY 的报价 20.7 大于 1，对应负边成本。UCS 最优性证明依赖非负边，因此这个输出只说明原规则返回了哪条路径，无法证明全局兑换结果最好。报价是原程序的静态表。

下一节用同一组硬币比较贪心搜索和 A*。[1.4 金融案例](<../../1.4 Informed Search/finance/README.md>)
