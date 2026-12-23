# 2.1 约束满足与约束图 · 金融案例

在本节的 `finance` 目录启动 SBCL，按顺序运行文中的表达式。

公司有 7 个候选项目、20 名操作员和 9,500 的资金。项目 2、4、6 最多同时做两个。原作者用整数规划求最大回报。Lisp 保留整张数据表和所有约束，先把可行性写成 CSP，再对可行组合比较回报。[原始数据](https://github.com/rahman41i/Logistics-ILP-Optimization/blob/a4bc154375f1b7f65b3ac0b7a2a1e3d9c60bcce5/company_projects.dat) · [原始模型](https://github.com/rahman41i/Logistics-ILP-Optimization/blob/a4bc154375f1b7f65b3ac0b7a2a1e3d9c60bcce5/company_projects.mod) · [原作者公布的解](https://github.com/rahman41i/Logistics-ILP-Optimization/tree/a4bc154375f1b7f65b3ac0b7a2a1e3d9c60bcce5) · [Lisp 实现](<finance-budget.lisp>)

- **变量、值域与完整赋值**。每个 $x_i$ 表示项目是否入选，值域是 $\{0,1\}$。每个项目只做一次取舍，所以有 $2^7=128$ 个完整赋值。资金和人手限制同时关联七个变量。
- **高阶约束**。$x_2+x_4+x_6\le2$ 是一个三元关系。把它画成三条两两互斥的边会误删合法方案。约束图可以画一个带上限 2 的约束节点，连接这三个变量。
- **二元与一元约束**。在搜索分支 $x_2=1$ 上，代入后只剩 $x_4+x_6\le1$。继续令 $x_4=1$，就推出 $x_6=0$。这是从同一条公开约束推导出的限制，未增加项目规则。
- **约束图和搜索树**。约束图记录哪些变量共同消耗资源，搜索树的每层决定一个项目是否入选。三项联动约束看似独立，但全部项目共享两项资源，不能把这三项与其余项目分别求最优后简单合并。
- **剪枝**。一旦已选项目超过人手或预算，后续添加项目无法把消耗降回来。此时整棵子树都可丢弃。代码在完整检查与逐步检查之间切换，直接验证剪枝是否会遗漏可行方案。

```lisp
(load "finance-budget.lisp")
(capital-budget:solve :prune nil)
(capital-budget:solve :prune t)
(capital-budget:totals '(1 6 7))   ; (19 7350 19250)
(capital-budget:check)
```

两次都找到 52 个可行组合。完整枚举检查 128 个叶节点，提前过滤后有 52 个叶节点通过检查。两者最优选择均为 1、6、7，回报 19,250，与上游两种求解器一致。这里的叶节点数没有计入中间检查次数。
