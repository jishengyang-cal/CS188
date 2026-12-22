# 2.2 求解约束满足问题（Solving Constraint Satisfaction Problems）

上一节介绍了如何用变量、值域和约束描述一个问题。这一节讨论如何找到一组满足全部约束的赋值。

**回溯搜索（Backtracking Search）** 沿着一条分支逐个给变量赋值。如果当前变量的所有候选值都试完了，仍然找不到解，就退回上一层，改试上一个变量的下一个值。

## 1. 回溯搜索如何改进朴素 DFS

回溯搜索采用深度优先的顺序。教材的对照组是等到完整赋值才检查约束的朴素 DFS。回溯搜索利用了 CSP 的两个特点。

### 1.1 同一组赋值只需考虑一种顺序

先给 A 涂红色，再给 B 涂绿色，与先给 B 涂绿色，再给 A 涂红色，最后得到的地图相同。这就是赋值的可交换性（commutativity）。

因此可以固定顺序，第一层只给 A 选颜色，第二层只给 B 选颜色，第三层只给 C 选颜色。每一层仍要尝试不同的颜色。

### 1.2 赋值过程中就检查约束

假设 A 和 B 相邻，A 已经是红色。此时直接跳过 B 的红色选项。无论后面怎样给 C 着色，都无法消除 A、B 同色的冲突。

| 情况 | 操作 |
|---|---|
| 当前颜色与已赋值的邻居冲突 | 跳过这个颜色，在同一层试下一个 |
| 当前颜色与已赋值的邻居没有冲突 | 暂时保留它，进入下一层 |
| 当前层的所有选择都失败 | 退回上一层，改变之前的选择 |
| 所有变量都已合法赋值 | 返回完整解 |
| 最外层也用尽了所有选择 | 返回无解 |

## 2. 走一遍地图着色

为了让回溯过程清楚可见，这里用三个两两相邻的地区，并额外规定 C 不能用蓝色。图中的线表示相邻地区必须异色。

```mermaid
graph TD
    A["A 红、绿、蓝"] --- B["B 红、绿、蓝"]
    A --- C["C 红、绿"]
    B --- C
```

| 变量 | 按尝试顺序排列的值域 |
|---|---|
| A | 红、绿、蓝 |
| B | 红、绿、蓝 |
| C | 红、绿 |

三个二元约束是 $A\ne B$、$A\ne C$、$B\ne C$。固定赋值顺序为 A、B、C，找到第一个解就停止。

### 2.1 逐步执行

| 步骤 | 尝试 | 结果 |
|---:|---|---|
| 1 | A 选红 | 暂时保留，进入 B |
| 2 | B 选红 | 与 A 冲突，跳过红色 |
| 3 | B 选绿 | 与 A 不冲突，进入 C |
| 4 | C 选红 | 与 A 冲突，继续试绿 |
| 5 | C 选绿 | 与 B 冲突，C 的值域已用尽 |
| 6 | 从 C 退回 B | 撤销 B 的绿色，保留 A 的红色 |
| 7 | B 改选蓝 | 与 A 不冲突，重新进入 C |
| 8 | C 选红 | 与 A 冲突，跳过红色 |
| 9 | C 选绿 | 与 A、B 都不冲突，找到解 |

**第 2 步是剪枝，第 6 步是回溯。** 第 2 步仍然在给 B 选颜色。第 6 步已经试完 C 的所有颜色，必须改变之前的决定。

为什么保留 A 的红色？因为 B 还有蓝色没试。只有 B 的所有可能选择都失败，才需要退回 A。

### 2.2 阅读搜索树

从上往下读。下图只画出找到第一个解之前尝试过的分支。每条向下的边表示尝试给下一个变量赋值。

```mermaid
flowchart TD
    A["A 红"] --> R["B 红，冲突"]
    A --> G["B 绿"]
    A --> B["B 蓝"]
    G --> X["C 红，与 A 冲突"]
    G --> Y["C 绿，与 B 冲突"]
    B --> Z["C 红，与 A 冲突"]
    B --> OK["C 绿，成功"]
    style R fill:#fee2e2,color:#111
    style X fill:#fee2e2,color:#111
    style Y fill:#fee2e2,color:#111
    style Z fill:#fee2e2,color:#111
    style OK fill:#dcfce7,color:#111
```

B 选绿的两个子分支都失败后，程序回到给 B 选颜色的那一层，再尝试 B 选蓝。最终答案为 **A 红、B 蓝、C 绿**。

## 3. 递归伪代码

```text
回溯(当前赋值):
    如果所有变量都已赋值:
        返回当前赋值

    选择下一个未赋值的变量 X
    对 X 的每个候选值 v:
        如果 v 与已有赋值冲突:
            跳过 v
        新赋值 = 在当前赋值上添加 X = v
        结果 = 回溯(新赋值)
        如果结果成功:
            返回结果

    返回失败
```

这里的“返回失败”只表示当前分支无解。上一层收到失败后，继续自己的循环。只有最外层也返回失败，才能判定整个问题无解。

## 4. Common Lisp 交互式演示

在 SBCL 的 `*` 提示符下，按顺序输入下面的代码。示例用 `:a`、`:b`、`:c` 表示地区，用 `:red`、`:green`、`:blue` 表示颜色。

### 4.1 定义变量、值域与约束

```lisp
;; 列表顺序决定变量顺序，每行剩余元素是候选颜色。
;; Each entry holds one variable followed by its domain.
(defparameter *bt-domains*
  '((:a :red :green :blue)
    (:b :red :green :blue)
    (:c :red :green)))

;; 本例中三个地区两两相邻，已使用的颜色不能再选。
;; All regions touch, so every assigned color must differ.
(defun bt-allowed-p (color assigned)
  (not (find color assigned :key #'second)))
```

`assigned` 保存已经选定的“地区、颜色”对。下面两次调用分别测试 B 能否选红色、绿色。

```lisp
(bt-allowed-p :red   '((:a :red)))  ; NIL
(bt-allowed-p :green '((:a :red)))  ; T
```

一般地图中，只需检查与当前地区相邻的已着色地区。这里能直接检查所有已选颜色，是因为三个地区两两相邻。

### 4.2 实现递归回溯

```lisp
(defun bt-solve (&optional (remaining *bt-domains*) (assigned nil))
  ;; 递归终点。所有地区都已合法着色。All regions are colored.
  (when (null remaining)
    (return-from bt-solve (reverse assigned)))

  ;; 取出第一个未赋值地区及其候选颜色。Pick the next variable.
  (let* ((entry (first remaining))
         (region (first entry))
         (colors (rest entry)))
    (dolist (color colors)
      (format t "~&Try ~a = ~a  " region color)
      (if (not (bt-allowed-p color assigned))
          (format t "SKIP~%")
          (progn
            (format t "KEEP~%")
            ;; CONS 建立新列表，上一层的赋值保持原样。
            ;; Recurse with a new assignment, preserving the old one.
            (let ((answer (bt-solve (rest remaining)
                                    (cons (list region color) assigned))))
              (when answer
                (return-from bt-solve answer))
              ;; 子问题无解，继续本层循环。Try the next color here.
              (format t "BACKTRACK: undo ~a = ~a~%" region color)))))
    ;; 本层所有颜色都失败。Report failure to the caller.
    nil))
```

### 4.3 运行并观察

```lisp
(bt-solve)
```

输出如下。最后一行是 REPL 显示的返回值。

```text
Try A = RED  KEEP
Try B = RED  SKIP
Try B = GREEN  KEEP
Try C = RED  SKIP
Try C = GREEN  SKIP
BACKTRACK: undo B = GREEN
Try B = BLUE  KEEP
Try C = RED  SKIP
Try C = GREEN  KEEP
((:A :RED) (:B :BLUE) (:C :GREEN))
```

| 输出 | 含义 |
|---|---|
| `KEEP` | 暂时保留当前选择，向下一层递归 |
| `SKIP` | 这个颜色已经冲突，留在本层 |
| `BACKTRACK` | 下层找不到解，撤销本层刚才的选择 |

**代码中为什么没有删除颜色的语句？** 每次调用用 `cons` 创建一个新的列表头。下层调用结束时，上层的 `assigned` 仍然保存着原来的赋值，因此可以直接尝试下一个颜色。

### 4.4 自己试一次无解的情况

给三个两两相邻的地区都只提供红、绿两种颜色。

```lisp
(bt-solve '((:a :red :green)
            (:b :red :green)
            (:c :red :green)))
;; 尝试完所有合法分支后，最终返回 NIL。
```

这次会一直回溯到 A。即使把 A 改成绿色，也无法给三个地区分配三种不同的颜色。这次调用不会改变原来的值域，再次执行 `(bt-solve)` 即可恢复原例。

## 5. 回溯能节省多少搜索？

本例有 $3\times3\times2=18$ 种完整赋值。按相同顺序搜索时，朴素 DFS 要检查到第 6 个完整赋值才找到第一个解。回溯搜索提前排除冲突，只有 1 个完整赋值通过检查。这个数字没有计入中间的候选尝试，不能直接当作运行时间的倍数。

对于有限个变量和有限值域，逐一尝试所有合法选择的回溯搜索是完备的。最坏情况下仍可能需要指数级搜索。

## 6. 后续改进方向

| 方法 | 核心问题 | 在本例中的做法 |
|---|---|---|
| 过滤（Filtering） | 哪些值已经不可能？ | A 选红后，提前从 B、C 的候选颜色中排除红色 |
| 变量排序（Variable Ordering） | 先给谁赋值？ | 优先选择候选颜色最少的 C |
| 值排序（Value Ordering） | 先试哪个颜色？ | A 选红后，B 优先试蓝，给 C 留下绿色 |
| 利用结构（Structural Exploitation） | 问题能否拆开？ | 如果地图有互不相连的区域组，可以分组求解 |

**记忆要点**：当前颜色冲突就换颜色，当前变量无路可走就退一层，全部变量都合法赋值就返回解。
