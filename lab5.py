import re
import matplotlib.pyplot as plt
import matplotlib.patches as patches

OP_DURATIONS = {
    '+': 1,
    '-': 1,
    '*': 2,
    '/': 4,
    'READ': 1,
    'WRITE': 1
}

class Node:
    def __init__(self, op, left=None, right=None, val=None):
        self.op = op
        self.left = left
        self.right = right
        self.val = val
        self.task_id = None

    def __repr__(self):
        if self.op == 'VAL':
            return str(self.val)
        return f"({self.left} {self.op} {self.right})"

def tokenize(expr):
    raw = re.findall(r'\d+\.\d+|\d+|[a-zA-Z_]\w*|[+\-*/()]', expr.replace(" ", ""))
    toks, prev = [], '('
    for t in raw:
        if t == '-' and prev in ('(', '+', '-', '*', '/'):
            toks.extend(['0', '-'])
        elif t == '+' and prev in ('(', '+', '-', '*', '/'):
            continue
        else:
            toks.append(t)
        prev = t
    return toks

class Parser:
    def __init__(self, tokens):
        self.tokens = tokens
        self.pos = 0

    def look(self):
        return self.tokens[self.pos] if self.pos < len(self.tokens) else None

    def get_token(self):
        t = self.look()
        self.pos += 1
        return t

    def parse_primary(self):
        t = self.get_token()
        if t == '(':
            sub = self.parse_add()
            if self.look() == ')':
                self.get_token()
            return sub
        return Node('VAL', val=t)

    def parse_mul(self):
        node = self.parse_primary()
        while self.look() in ('*', '/'):
            op = self.get_token()
            right = self.parse_primary()
            node = Node(op, node, right)
        return node

    def parse_add(self):
        node = self.parse_mul()
        while self.look() in ('+', '-'):
            op = self.get_token()
            right = self.parse_mul()
            node = Node(op, node, right)
        return node

def build_graph_dynamic(root):
    op_nodes = []
    order_counter = 0

    def _collect(n):
        nonlocal order_counter
        if not n or n.op == 'VAL':
            return 0
        lh = _collect(n.left)
        rh = _collect(n.right)
        level = max(lh, rh) + 1
        order_counter += 1
        op_nodes.append({
            'node': n,
            'level': level,
            'order': order_counter
        })
        return level

    _collect(root)
    op_nodes.sort(key=lambda item: (item['level'], item['order']))

    for idx, item in enumerate(op_nodes, 1):
        item['node'].task_id = idx

    tasks_dict = {}
    for idx, item in enumerate(op_nodes, 1):
        n = item['node']
        deps = []
        if n.left and n.left.task_id is not None:
            deps.append(n.left.task_id)
        if n.right and n.right.task_id is not None:
            deps.append(n.right.task_id)

        tasks_dict[idx] = {
            'name': f"{idx}[{n.op}]",
            'op': n.op,
            'dur': OP_DURATIONS.get(n.op, 1),
            'deps': sorted(deps)
        }

    return tasks_dict

class TaskRuntime:
    def __init__(self, tid, info):
        self.id = tid
        self.name = info['name']
        self.op = info['op']
        self.dur = info['dur']
        self.deps = list(info['deps'])
        self.phase = 'WAIT_DISPATCH'
        self.rem_time = 0
        self.pe = None
        self.exec_pe = None
        self.bank = None
        self.read_label = ""

def simulate_accurate(tasks_dict, num_pes=5, num_banks=1):
    tasks = {tid: TaskRuntime(tid, info) for tid, info in tasks_dict.items()}
    task_order = sorted(tasks.keys())
    history = []
    tick = 0

    while not all(t.phase == 'DONE' for t in tasks.values()):
        tick += 1

        busy_pes = {}
        busy_banks = {}

        for t in tasks.values():
            if t.phase in ('READING', 'RUNNING', 'WAIT_WRITE', 'WRITING'):
                if t.pe is not None:
                    busy_pes[t.pe] = t
            if t.phase in ('READING', 'WRITING'):
                if t.bank is not None:
                    busy_banks[t.bank] = t

        for tid in task_order:
            t = tasks[tid]
            if t.phase == 'WAIT_WRITE':
                free_b = next((b for b in range(1, num_banks + 1) if b not in busy_banks), None)
                if free_b is not None:
                    t.phase = 'WRITING'
                    t.rem_time = OP_DURATIONS['WRITE']
                    t.bank = free_b
                    busy_banks[free_b] = t
                    busy_pes[t.pe] = t

        for tid in task_order:
            t = tasks[tid]
            if t.phase == 'READY':
                target_pe = t.pe if (t.pe and t.pe not in busy_pes) else None
                if target_pe is None:
                    target_pe = next((p for p in range(1, num_pes + 1) if p not in busy_pes), None)
                if target_pe is not None:
                    t.pe = target_pe
                    t.exec_pe = target_pe
                    t.phase = 'RUNNING'
                    t.rem_time = t.dur
                    busy_pes[target_pe] = t

        for tid in task_order:
            t = tasks[tid]
            if t.phase == 'WAIT_DISPATCH':
                if all(tasks[d].phase == 'DONE' for d in t.deps):

                    target_pe = None
                    if t.deps:
                        last_dep_pe = tasks[t.deps[-1]].exec_pe
                        if last_dep_pe is not None and last_dep_pe not in busy_pes:
                            target_pe = last_dep_pe

                    if target_pe is None:
                        target_pe = next((p for p in range(1, num_pes + 1) if p not in busy_pes), None)

                    if target_pe is not None:
                        if not t.deps:
                            free_b = next((b for b in range(1, num_banks + 1) if b not in busy_banks), None)
                            if free_b is not None:
                                t.phase = 'READING'
                                t.rem_time = OP_DURATIONS['READ']
                                t.bank = free_b
                                t.pe = target_pe
                                t.exec_pe = target_pe
                                t.read_label = f"R [*{t.id}]"
                                busy_banks[free_b] = t
                                busy_pes[target_pe] = t
                        else:
                            remote_deps = [d for d in t.deps if tasks[d].exec_pe != target_pe]

                            if not remote_deps:
                                t.pe = target_pe
                                t.exec_pe = target_pe
                                t.phase = 'RUNNING'
                                t.rem_time = t.dur
                                busy_pes[target_pe] = t
                            else:
                                free_b = next((b for b in range(1, num_banks + 1) if b not in busy_banks), None)
                                if free_b is not None:
                                    t.phase = 'READING'
                                    t.rem_time = OP_DURATIONS['READ']
                                    t.bank = free_b
                                    t.pe = target_pe
                                    t.exec_pe = target_pe
                                    t.read_label = f"R [{','.join(map(str, remote_deps))}]"
                                    busy_banks[free_b] = t
                                    busy_pes[target_pe] = t

        b_cols = ["-"] * num_banks
        p_cols = ["-"] * num_pes

        for t in tasks.values():
            if t.phase == 'READING':
                if t.bank: b_cols[t.bank - 1] = t.read_label
                if t.pe:   p_cols[t.pe - 1] = t.read_label
            elif t.phase == 'RUNNING':
                if t.pe:   p_cols[t.pe - 1] = f"[{t.id}]"
            elif t.phase == 'WRITING':
                if t.bank: b_cols[t.bank - 1] = f"W [{t.id}]"
                if t.pe:   p_cols[t.pe - 1] = f"W [{t.id}]"

        history.append((tick, b_cols, p_cols))

        for t in tasks.values():
            if t.phase in ('READING', 'RUNNING', 'WRITING'):
                t.rem_time -= 1
                if t.rem_time == 0:
                    if t.phase == 'READING':
                        t.phase = 'READY'
                        t.bank = None
                    elif t.phase == 'RUNNING':
                        t.phase = 'WAIT_WRITE'
                    elif t.phase == 'WRITING':
                        t.phase = 'DONE'
                        t.bank = None
                        t.pe = None
    return tasks, history, tick

def plot_gantt_from_history(history, num_pes, num_banks, Tp, T1, Kp, Ep, expr_str):
    fig, ax = plt.subplots(figsize=(14, 7))

    y_labels = [f"B{b}" for b in range(1, num_banks + 1)] + [f"P{p}" for p in range(1, num_pes + 1)]
    total_rows = len(y_labels)

    color_map = {
        'R': '#8ecae6',
        '[': '#a8dadc',
        'W': '#ffb703',
    }

    for row_idx in range(total_rows):
        is_bank = row_idx < num_banks
        col_idx = row_idx if is_bank else row_idx - num_banks

        t = 0
        while t < len(history):
            label = history[t][1][col_idx] if is_bank else history[t][2][col_idx]
            if label != "-":
                start_tick = t
                while t < len(history) and (history[t][1][col_idx] if is_bank else history[t][2][col_idx]) == label:
                    t += 1
                end_tick = t
                dur = end_tick - start_tick

                c_key = label[0] if label[0] in color_map else '['
                ax.barh(row_idx, dur, left=start_tick, height=0.7,
                        color=color_map.get(c_key, '#cccccc'), edgecolor='black', linewidth=1)
                ax.text(start_tick + dur / 2, row_idx, label,
                        ha='center', va='center', fontsize=8, fontweight='bold')
            else:
                t += 1

    ax.set_yticks(range(total_rows))
    ax.set_yticklabels(y_labels, fontsize=11, fontweight='bold')
    ax.invert_yaxis()
    ax.set_xlim(0, Tp)
    ax.set_xticks(range(0, Tp + 1))
    ax.set_xlabel("Такти часу (T)", fontsize=11, fontweight='bold')
    ax.grid(axis='x', linestyle='--', alpha=0.6)

    if num_banks > 0:
        ax.axhline(num_banks - 0.5, color='black', linewidth=1.8)

    legend_patches = [
        patches.Patch(facecolor=color_map['R'], edgecolor='black', label="Read (R)"),
        patches.Patch(facecolor=color_map['['], edgecolor='black', label="Execute ([i])"),
        patches.Patch(facecolor=color_map['W'], edgecolor='black', label="Write (W)")
    ]
    ax.legend(handles=legend_patches, loc='lower right', framealpha=0.95)
    ax.set_title(f"Вираз: {expr_str}\nT1 = {T1} т., Tp = {Tp} т., Kp = {Kp:.3f}, Ep = {Ep:.3f} ({Ep * 100:.1f}%)",
                 fontsize=11, fontweight='bold', pad=12)

    plt.tight_layout()
    plt.show()

def main():
    default_expr = "a*(b-4) - 2*b*c - c*d"
    expr_in = input(f"Введіть вираз Enter = {default_expr}: ").strip()
    expr_str = expr_in if expr_in else default_expr

    p_in = input("Введіть кількість процесорів Enter = 5: ").strip()
    b_in = input("Введіть кількість банок пам'яті Enter = 1: ").strip()

    num_pes = int(p_in) if p_in else 5
    num_banks = int(b_in) if b_in else 1

    tree = Parser(tokenize(expr_str)).parse_add()
    tasks_dict = build_graph_dynamic(tree)

    print("\nЗгенерований граф задач за ярусами:")
    for tid, info in tasks_dict.items():
        dep_str = f"залежить від {info['deps']}" if info['deps'] else "читає вхідні операнди з пам'яті"
        print(f"  Задача {info['name']:8s}: тривалість = {info['dur']} т. | {dep_str}")

    tasks, history, Tp = simulate_accurate(tasks_dict, num_pes=num_pes, num_banks=num_banks)
    _, _, T1 = simulate_accurate(tasks_dict, num_pes=1, num_banks=num_banks)

    Kp = T1 / Tp
    Ep = Kp / num_pes

    print("\n")
    print(f"Вхідний вираз:            {expr_str}")
    print(f"Дерево паралельної форми: {tree}")
    print(f"Параметри ПКС (Dataflow): Процесорів = {num_pes}, Банок пам'яті = {num_banks}")

    headers = ["Такт"] + [f"Банка {b}" for b in range(1, num_banks + 1)] + [f"PE {p}" for p in range(1, num_pes + 1)]
    col_w = 9
    fmt = "{:^5s} | " + " | ".join([f"{{:^{col_w}s}}"] * len(headers[1:]))
    print("\nПотактова таблиця завантаження ресурсів:")
    print("-" * len(fmt.format(*headers)))
    print(fmt.format(*headers))
    print("-" * len(fmt.format(*headers)))

    for tick, b_cols, p_cols in history:
        row = [str(tick)] + b_cols + p_cols
        print(fmt.format(*row))

    print("-" * len(fmt.format(*headers)))

    print(f"\n  Час послідовного виконання (T1, 1 процесор): {T1} тактів")
    print(f"  Час паралельного виконання (Tp, {num_pes} процесорів): {Tp} тактів")
    print(f"  Коефіцієнт прискорення (Kp = T1 / Tp):       {Kp:.3f}")
    print(f"  Ефективність роботи ПКС (Ep = Kp / P):       {Ep:.3f} ({Ep * 100:.1f}%)")

    plot_gantt_from_history(history, num_pes, num_banks, Tp, T1, Kp, Ep, expr_str)

if __name__ == "__main__":
    main()

