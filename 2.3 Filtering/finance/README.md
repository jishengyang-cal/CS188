# 2.3 过滤 · 为什么这份金融产品问卷填不完？

在金融推荐系统中，用户给出的风险意愿、投资期限和期望收益档位可能互相冲突。FSAdvisor 论文讨论了检查客户要求、定位不一致和解释推荐的实际用途。以下输入取自同一研究团队的公开教材章节，算法按 CS188 复现。[FSAdvisor，IAAI 2005，第 2 页](https://cdn.aaai.org/AAAI/2005/IAAI05-004.pdf#page=2) · [Felfernig 等，Developing Constraint-based Recommenders，例 1–4](https://web-ainf.aau.at/pub/jannach/files/BookChapter_RS-Handbook-2010.pdf#page=3) · [CS188 2.3](https://inst.eecs.berkeley.edu/~cs188/textbook/csp/filtering.html)

## 先用产品表理解过滤

原文例 1–3 给出三条产品记录和一组客户要求。代码只实现这位客户触发的过滤条件。表中收益率是教材里的产品属性。

| 产品 | 收益率字段 | 风险 | 最低年限 | 机构 |
|---|---:|---|---:|---|
| 储蓄 | 3 | 低 | 1 | A |
| 债券 | 5 | 中 | 5 | B |
| 权益 | 9 | 高 | 10 | B |

客户是初学者，风险意愿低，期限短，并指定储蓄。低风险条件先筛去后两项。剩下的储蓄最低年限 1 小于 3，符合短期要求，也满足其他条件。运行 `(fin-filter:products)` 会得到 `((:SAVINGS 3 :LOW 1 :A))`，与例 3 对应。[原始产品与要求，第 4 页](https://web-ainf.aau.at/pub/jannach/files/BookChapter_RS-Handbook-2010.pdf#page=4)

## 再看规则之间的冲突

原文例 4 给出另一套独立的问卷规则。2.3–2.5 共用这五条规则和原文测试 e1。为保留原文的离散标签，代码把 7–9% 档与单列的最高档分开表示。代码不接受连续百分数，也不自行决定边界上的 9% 应归入哪一档。[例 4 和 e1，第 8 页](https://web-ainf.aau.at/pub/jannach/files/BookChapter_RS-Handbook-2010.pdf#page=8)

| 编号 | 触发条件 | 对另一字段的限制 |
|---|---|---|
| CR1 | 中风险意愿 | 期限不能是短期 |
| CR2 | 高风险意愿 | 期限必须是长期 |
| CR3 | 长期 | 收益档只能是 4–6% 或 7–9% |
| CR4 | 最高收益档 | 风险意愿必须是高 |
| CR5 | 7–9% 档 | 风险意愿不能是低 |

收益档由低到高写成 `:lower`、`:middle`、`:upper`、`:top`，分别对应原文的 1–3%、4–6%、7–9% 和最高档。风险意愿是 `:risk`，期限是 `:term`，收益档是 `:return`。

### 跟踪被删除的值

1. **节点一致性**。原文 e1 已指定高风险意愿和最高收益档。两个值域各缩成一个值，期限仍有三项。
2. **前向检查**。只固定高风险意愿，CR2 就要求长期。这一步只检查风险和另外两个字段的关系，收益档还有四种选择。
3. **支持值与 AC-3**。在 e1 上检查期限 → 风险，高风险只支持长期。再检查期限 → 收益，最高档不能支持长期，期限变成空域。若有字段缩小且非空，程序把所有指向它的弧重新入队。
4. **弧一致与三一致**。去掉 e1 的两个固定条件，完整值域可以通过 AC-3。最高收益档单看风险能找到高风险，单看期限能找到短期。但高风险和短期相互冲突。高风险与最高档这一对本身合法，却无法扩展到任一期限，所以该问题不满足三一致性，也不满足强三一致性。

原文把 e1 的冲突定位到 CR2 和 CR3。上面每条弧的执行次序是本地程序的追踪结果。三个变量有六条有向弧，最大值域大小为 4。教材的 $O(ed^3)$ 指约束判断次数的最坏量级，实际遇到空域即可提前结束。

## SBCL 练习

在该 `finance` 目录启动 SBCL，加载 [finance-filtering.lisp](./finance-filtering.lisp)。

```lisp
(load "finance-filtering.lisp")
(fin-filter:products)
(fin-filter:forward (fin-filter:domains) :risk :high)
(fin-filter:ac3 (fin-filter:domains))            ; 完整值域，返回 T 和域表
(fin-filter:ac3 (fin-filter:domains t) :trace t) ; 原文 e1，返回 NIL 和含空域的表
(fin-filter:third-witness)                       ; 分别列出每种期限违反的规则
(fin-filter:demo)
```

观察 `(:TERM)`。它只剩下字段名，后面没有可选值。失败的是指定了 e1 的分支。下一节会计算保留原规则但不预设客户要求时，共有多少组合法填写方式。
