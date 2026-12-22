# 2.1 约束满足问题（Constraint Satisfaction Problems，CSP）

**给每个变量选一个值，让所有约束同时成立。** 数独、八皇后、地图着色和排课都可以这样建模。

路径搜索通常关心怎样从起点走到终点。基本 CSP 关心最终赋值是否满足所有条件。例如解数独时，先填哪个格子会影响求解速度，但不影响最终棋盘是否正确。

## 1. CSP 的三个组成部分

$$
\mathrm{CSP}=(X,D,C)
$$

| 符号 | 概念 | 要回答的问题 | 例子 |
|---|---|---|---|
| $X$ | 变量（Variables） | 需要确定什么？ | $A,B,C$ |
| $D$ | 值域（Domains） | 每个变量可以取哪些值？ | 三个变量都从 1、2、3 中选 |
| $C$ | 约束（Constraints） | 哪些条件必须同时成立？ | $A<B$ 且 $B<C$ |

不同变量可以有不同的值域。这个例子中，唯一满足条件的解是 $(A,B,C)=(1,2,3)$。

### 用 Common Lisp 检查一个解

在 SBCL 中按顺序运行本节的代码块。

```lisp
;; 三个变量共用同一个值域
(defparameter *domain* '(1 2 3))

;; 检查两个大小关系
(defun valid-p (a b c)
  (and (< a b) (< b c)))

(valid-p 1 2 3)  ; T
(valid-p 2 1 3)  ; NIL
```

### 穷举所有赋值

```lisp
(defun solve-csp ()
  (dolist (a *domain*)
    (dolist (b *domain*)
      (dolist (c *domain*)
        (when (valid-p a b c)
          (format t "A=~a B=~a C=~a~%" a b c))))))

(solve-csp)
```

在 REPL 中会看到两行输出。

```text
A=1 B=2 C=3
NIL
```

第一行是 `format` 打印的解。第二行是最外层 `dolist` 的默认返回值。这个程序一共检查了 $3^3=27$ 种完整赋值。

## 2. N 皇后问题（N-Queens）

在 $N\times N$ 的棋盘上放置 $N$ 个皇后，要求任意两个皇后都不能互相攻击。先看一个 4 皇后的解。

| 行号 | 第 1 列 | 第 2 列 | 第 3 列 | 第 4 列 |
|---|:---:|:---:|:---:|:---:|
| 第 1 行 | | ♛ | | |
| 第 2 行 | | | | ♛ |
| 第 3 行 | ♛ | | | |
| 第 4 行 | | | ♛ | |

### 2.1 变量和值域

每个格子对应一个变量 $X_{ij}$。其中 $i$ 表示行，$j$ 表示列。4×4 棋盘共有 16 个变量，每个变量有两个取值。

- 0 表示空格。
- 1 表示有皇后。

```lisp
;; #2A 表示二维数组
(defparameter *board*
  #2A((0 1 0 0)
      (0 0 0 1)
      (1 0 0 0)
      (0 0 1 0)))

;; 数组从 0 开始计数。第 1 行、第 2 列的下标是 0、1。
(aref *board* 0 1)  ; 1
```

### 2.2 五条约束

| 约束 | 数学表达或判断方法 |
|---|---|
| 每行最多一个皇后 | 对每一行 $i$，$\sum_j X_{ij}\leq 1$ |
| 每列最多一个皇后 | 对每一列 $j$，$\sum_i X_{ij}\leq 1$ |
| 同一条左上至右下的对角线最多一个皇后 | 同一条线上 $i-j$ 相同 |
| 同一条右上至左下的对角线最多一个皇后 | 同一条线上 $i+j$ 相同 |
| 棋盘上恰好有 $N$ 个皇后 | $\sum_{i,j}X_{ij}=N$ |

为什么还需要最后一条？空棋盘也满足前四条。

教材把同一行中两个不同格子的允许取值写成下面的集合。

$$
(X_{ij},X_{ik})\in\{(0,0),(0,1),(1,0)\},\quad j\ne k
$$

只缺少 $(1,1)$，即这两个格子不能同时放皇后。相同的规则也适用于同一列或同一条对角线上的两个不同格子。

### 2.3 用一个函数检查两个方向的对角线

如果两个不同格子的行差绝对值等于列差绝对值，它们就在同一条对角线上。

$$
|r_1-r_2|=|c_1-c_2|
$$

```lisp
(defun same-diagonal-p (r1 c1 r2 c2)
  (= (abs (- r1 r2)) (abs (- c1 c2))))

(same-diagonal-p 1 1 2 2)  ; T
(same-diagonal-p 1 3 2 2)  ; T
(same-diagonal-p 1 1 2 3)  ; NIL
```

## 3. 建模如何影响搜索空间

如果有 $n$ 个变量，每个变量都有 $d$ 个候选值，忽略约束时，一共有 $d^n$ 种完整赋值。变量数量增长时，组合数量会迅速增加，这叫作**组合爆炸**。

以八皇后为例，同一个问题可以用三种方式表示。

| 表示方法 | 已经满足的条件 | 初始候选数量 |
|---|---|---:|
| 64 个格子各选 0 或 1 | 每格至多一个皇后 | $2^{64}$，约 1.84 × 10¹⁹ |
| 每列选一个行号 | 每列恰好一个皇后 | $8^8=16,777,216$ |
| 把 1 到 8 的行号排成一个排列 | 每行、每列恰好一个皇后 | $8!=40,320$ |

第三种方法只需要再检查对角线冲突。上面的四皇后棋盘按列记录行号，就是 `(3 1 4 2)`。

一般的有限域 CSP 求解是 NP-hard 的。某些具有特殊约束结构的问题可以在多项式时间内求解。表里的数字是原始候选数量，实际算法可以通过剪枝减少检查次数。

## 4. 部分赋值与剪枝（Partial Assignment and Pruning）

回到 $A<B<C$。用 `NIL` 表示尚未赋值的位置。

| 当前赋值 | 如何处理 |
|---|---|
| `(NIL NIL NIL)` | 先选择 A 的值 |
| `(1 NIL NIL)` | 接着选择 B 的值 |
| `(1 2 NIL)` | 已满足 A < B，继续选择 C |
| `(1 2 3)` | 全部变量已赋值，所有约束成立 |
| `(2 1 NIL)` | 已违反 A < B，任何 C 都无法补救 |

**剪枝**就是提前放弃已经不可能产生有效解的分支。

下面只展示部分搜索分支。每条边表示给一个新变量赋值。

```mermaid
flowchart TD
    S["尚未赋值"] --> A["A = 1"]
    S --> B["A = 2"]
    A --> A1["B = 1，剪枝"]
    A --> A2["B = 2"]
    B --> B1["B = 1，剪枝"]
    A2 --> C1["C = 2，剪枝"]
    A2 --> C2["C = 3，得到解"]
    style A1 fill:#fecaca,color:#111
    style B1 fill:#fecaca,color:#111
    style C1 fill:#fecaca,color:#111
    style C2 fill:#bbf7d0,color:#111
```

### 用 Lisp 提前检查约束

```lisp
(defun solve-pruned ()
  (dolist (a *domain*)
    (dolist (b *domain*)
      ;; 只在 A < B 成立时才尝试 C
      (when (< a b)
        (dolist (c *domain*)
          (when (< b c)
            (format t "A=~a B=~a C=~a~%" a b c)))))))

(solve-pruned)
```

只有三组 A、B 能进入最内层循环，分别是 (1, 2)、(1, 3)、(2, 3)。每组尝试三个 C，因此完整赋值的检查次数从 27 次降到 9 次，答案保持不变。

## 2.1.1 约束图（Constraint Graphs）

在二元约束图中，**节点表示变量，边表示两个变量之间的约束**。

### 1. 地图着色（Map Coloring）

用红、绿、蓝三种颜色给四个地区着色。相邻地区的颜色必须不同。下图的连线表示相邻关系，节点中写出了一组可行的颜色。

```mermaid
graph TD
    A["A 红"] --- B["B 绿"]
    A --- C["C 蓝"]
    B --- C
    B --- D["D 红"]
    C --- D
    style A fill:#fecaca,color:#111
    style B fill:#bbf7d0,color:#111
    style C fill:#bfdbfe,color:#111
    style D fill:#fecaca,color:#111
```

A 和 D 之间没有边，因此可以同为红色。B 和 C 之间有边，因此必须使用不同颜色。

```lisp
;; 变量、值域和二元约束
(defparameter *regions* '(a b c d))
(defparameter *colors* '(:red :green :blue))
(defparameter *edges* '((a b) (a c) (b c) (b d) (c d)))

(defun different-color-p (a b)
  (not (eq a b)))

(different-color-p :red :blue)  ; T
(different-color-p :red :red)   ; NIL

;; 检查每个地区都有合法颜色，并且每条边的两端颜色不同
(defun valid-map-p (assignment)
  (flet ((color (region) (second (assoc region assignment))))
    (and (every (lambda (r) (member (color r) *colors*)) *regions*)
         (every (lambda (edge)
                  (different-color-p (color (first edge))
                                     (color (second edge))))
                *edges*))))

(valid-map-p '((a :red) (b :green) (c :blue) (d :red)))    ; T
(valid-map-p '((a :red) (b :green) (c :green) (d :red)))   ; NIL
```

### 2. 三种约束

| 类型 | 涉及变量数 | 例子 | 表示方法 |
|---|---:|---|---|
| 一元约束（Unary） | 1 | A 不能是红色 | 从 A 的值域删除红色 |
| 二元约束（Binary） | 2 | A 和 B 不能同色 | 在 A、B 之间连边 |
| 高阶约束（Higher-order） | 至少 3 | A + B + C = 10 | 用超边或单独的约束节点连接相关变量 |

```lisp
;; 一元约束。REMOVE 返回新列表，原来的 *colors* 保持不变。
(remove :red *colors*)  ; (:GREEN :BLUE)

;; 高阶约束。这里的 A、B、C 是数字。
(defun sum-constraint (a b c)
  (= (+ a b c) 10))

(sum-constraint 2 3 5)  ; T
(sum-constraint 1 2 3)  ; NIL
```

### 3. 约束图与状态空间图

| 比较项 | 状态空间图（State Space Graph） | 约束图（Constraint Graph） |
|---|---|---|
| 节点 | 一个状态，例如一组部分赋值 | 一个变量，例如地区 A |
| 边 | 可以执行的一次状态转移 | 变量之间的限制 |
| 地图着色中的例子 | 给尚未着色的 A 涂红色 | A 和 B 不能同色 |
| 用途 | 展示怎样逐步构造解 | 分析哪些变量会互相影响 |

读约束图时，可以先找没有连边的变量、连接最多的变量，以及彼此分离的部分。如果两个部分之间没有任何约束，就可以分别求解再合并答案。
