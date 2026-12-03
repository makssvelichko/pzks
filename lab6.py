import re
import random
from collections import deque
import matplotlib.pyplot as plt
import matplotlib.patches as patches

OP_DURATIONS = {
    '+': 1,
    '-': 1,
    '*': 2,
    '/': 4,
    'READ': 1,
    'WRITE': 1,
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

    def to_infix(self, parent_prec=0, is_right=False):
        if self.op == 'VAL':
            return str(self.val)
        prec_map = {'+': 1, '-': 1, '*': 2, '/': 2}
        my_prec = prec_map.get(self.op, 3)
        l_str = self.left.to_infix(my_prec, False)
        r_str = self.right.to_infix(my_prec, True)
        if self.op == '-' and self.left.op == 'VAL' and self.left.val == '0':
            res = f"-{r_str}"
        else:
            res = f"{l_str} {self.op} {r_str}"
        need_parens = False
        if my_prec < parent_prec:
            need_parens = True
        elif my_prec == parent_prec and is_right and self.op in ('-', '/'):
            need_parens = True
        return f"({res})" if need_parens else res


def get_tree_height(node):
    if not node or node.op == 'VAL':
        return 0
    if node.op == '-' and node.left.op == 'VAL' and node.left.val == '0':
        return get_tree_height(node.right)
    return max(get_tree_height(node.left), get_tree_height(node.right)) + 1


def count_operations(node):
    if not node or node.op == 'VAL':
        return 0
    if node.op == '-' and node.left.op == 'VAL' and node.left.val == '0':
        return count_operations(node.right)
    return 1 + count_operations(node.left) + count_operations(node.right)


def eval_tree_numeric(node, env):
    if node.op == 'VAL':
        try:
            return float(node.val)
        except ValueError:
            return env[node.val]
    l = eval_tree_numeric(node.left, env)
    r = eval_tree_numeric(node.right, env)
    if node.op == '+':
        return l + r
    if node.op == '-':
        return l - r
    if node.op == '*':
        return l * r
    if node.op == '/':
        return l / r if abs(r) > 1e-12 else 0.0
    return 0.0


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


def extract_add_terms(node, sign=1):
    if node.op == '+':
        return extract_add_terms(node.left, sign) + extract_add_terms(node.right, sign)
    elif node.op == '-':
        if node.left.op == 'VAL' and node.left.val == '0':
            return extract_add_terms(node.right, -sign)
        return extract_add_terms(node.left, sign) + extract_add_terms(node.right, -sign)
    return [(sign, node)]


def extract_mul_factors(node, is_div=False):
    if node.op == '*':
        return extract_mul_factors(node.left, is_div) + extract_mul_factors(node.right, is_div)
    elif node.op == '/':
        return extract_mul_factors(node.left, is_div) + extract_mul_factors(node.right, not is_div)
    return [(is_div, node)]


def build_balanced_tree(node, by_time=False):
    if not node or node.op == 'VAL':
        return node

    def weight(n):
        if by_time:
            if not n or n.op == 'VAL':
                return 0
            return max(weight(n.left), weight(n.right)) + OP_DURATIONS.get(n.op, 1)
        return get_tree_height(n)

    if node.op in ('*', '/'):
        factors = extract_mul_factors(node, False)
        nums = [build_balanced_tree(f, by_time) for is_d, f in factors if not is_d]
        dens = [build_balanced_tree(f, by_time) for is_d, f in factors if is_d]

        def _bal_mul(items):
            if not items:
                return Node('VAL', val='1')
            pool = list(items)
            while len(pool) > 1:
                pool.sort(key=lambda n: (weight(n), n.to_infix()))
                pool.append(Node('*', pool.pop(0), pool.pop(0)))
            return pool[0]

        num_t = _bal_mul(nums)
        if not dens:
            return num_t
        return Node('/', num_t, _bal_mul(dens))

    if node.op in ('+', '-'):
        raw_terms = extract_add_terms(node, 1)
        pool = [(s, build_balanced_tree(t, by_time)) for s, t in raw_terms]
        while len(pool) > 1:
            pool.sort(key=lambda item: (weight(item[1]), 0 if item[0] == 1 else 1, item[1].to_infix()))
            s1, n1 = pool.pop(0)
            s2, n2 = pool.pop(0)
            if s1 == 1 and s2 == 1:
                comb = (1, Node('+', n1, n2))
            elif s1 == 1 and s2 == -1:
                comb = (1, Node('-', n1, n2))
            elif s1 == -1 and s2 == 1:
                comb = (1, Node('-', n2, n1))
            else:
                comb = (-1, Node('+', n1, n2))
            pool.append(comb)

        final_s, final_n = pool[0]
        if final_s == -1:
            return Node('-', Node('VAL', val='0'), final_n)
        return final_n

    return node


def _factor_sort_key(f_str):
    if f_str.startswith('('):
        return (2, f_str)
    if f_str[0].isdigit():
        return (1, f_str)
    return (0, f_str)


class SignedTerm:
    def __init__(self, sign, nums, dens):
        self.sign = sign
        self.nums = list(nums)
        self.dens = list(dens)

    def copy(self):
        return SignedTerm(self.sign, self.nums, self.dens)

    def normalize(self):
        self.nums.sort(key=_factor_sort_key)
        self.dens.sort(key=_factor_sort_key)

    def to_str(self):
        num_s = "*".join(self.nums) if self.nums else "1"
        if self.dens:
            den_s = "/".join(self.dens)
            return f"{num_s}/{den_s}"
        return num_s


def ast_to_signed_terms(ast_node):
    raw = extract_add_terms(ast_node, 1)
    terms = []
    for s, t_node in raw:
        factors = extract_mul_factors(t_node, False)
        nums, dens = [], []
        for is_div, f_node in factors:
            if f_node.op in ('+', '-'):
                f_str = f"({f_node.to_infix().replace(' ', '')})"
            else:
                f_str = f_node.to_infix().replace(" ", "")
            (dens if is_div else nums).append(f_str)
        st = SignedTerm(s, nums, dens)
        st.normalize()
        terms.append(st)
    return terms


def terms_to_expr_str(terms, compact=False):
    if not terms:
        return "0"
    parts = []
    for i, t in enumerate(terms):
        ts = t.to_str()
        if i == 0:
            parts.append(ts if t.sign == 1 else f"-{ts}")
        else:
            if compact:
                parts.append(f"+{ts}" if t.sign == 1 else f"-{ts}")
            else:
                parts.append(f"+ {ts}" if t.sign == 1 else f"- {ts}")
    return "".join(parts) if compact else " ".join(parts)


def find_common_candidates(terms):
    counts = {}
    for idx, t in enumerate(terms):
        unique_in_term = set()
        for n in t.nums:
            unique_in_term.add(('mul', n))
        for d in t.dens:
            unique_in_term.add(('div', d))
        for key in unique_in_term:
            counts.setdefault(key, []).append(idx)
    cands = [(k_type, k_val, idxs) for (k_type, k_val), idxs in counts.items() if len(idxs) >= 2]
    cands.sort(key=lambda item: (-len(item[2]), 0 if item[1].startswith('(') else 1, 1 if item[1][0].isdigit() else 0, item[1]))
    return cands


def factor_single_step(terms, f_type, f_val):
    target_idxs = [i for i, t in enumerate(terms) if (f_type == 'mul' and f_val in t.nums) or (f_type == 'div' and f_val in t.dens)]
    if len(target_idxs) < 2:
        return terms, False

    selected, remaining = [], []
    insert_pos = target_idxs[0]

    for i, t in enumerate(terms):
        if i in target_idxs:
            tc = t.copy()
            (tc.nums if f_type == 'mul' else tc.dens).remove(f_val)
            selected.append(tc)
        else:
            remaining.append((i, t.copy()))

    for st in selected:
        st.normalize()
    selected.sort(key=lambda st: (1 if (st.nums and st.nums[0][0].isdigit()) or not st.nums else 0, st.to_str()))
    group_sign = 1
    if selected[0].sign == -1:
        group_sign = -1
        for st in selected:
            st.sign *= -1

    inner_expr = f"({terms_to_expr_str(selected, compact=True)})"
    new_term = SignedTerm(group_sign, [f_val, inner_expr], []) if f_type == 'mul' else SignedTerm(group_sign, [inner_expr], [f_val])
    new_term.normalize()

    result_terms, inserted = [], False
    for orig_i, r_term in remaining:
        if not inserted and orig_i > insert_pos:
            result_terms.append(new_term)
            inserted = True
        result_terms.append(r_term)
    if not inserted:
        result_terms.append(new_term)

    return result_terms, True


def get_one_step_neighbors(ast_node):
    neighbors = []
    if not ast_node or ast_node.op == 'VAL':
        return neighbors

    if ast_node.op in ('+', '-'):
        terms = ast_to_signed_terms(ast_node)
        for f_type, f_val, _ in find_common_candidates(terms):
            nxt_terms, ok = factor_single_step(terms, f_type, f_val)
            if ok:
                new_ast = Parser(tokenize(terms_to_expr_str(nxt_terms))).parse_add()
                neighbors.append((new_ast, f_val.strip("()")))

    for new_left, label in get_one_step_neighbors(ast_node.left):
        neighbors.append((Node(ast_node.op, new_left, ast_node.right), label))

    for new_right, label in get_one_step_neighbors(ast_node.right):
        neighbors.append((Node(ast_node.op, ast_node.left, new_right), label))

    return neighbors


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
        op_nodes.append({'node': n, 'level': level, 'order': order_counter})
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

        def get_operand_repr(operand):
            if not operand:
                return ""
            if operand.task_id is not None:
                return f"[{operand.task_id}]"
            return str(operand.val)

        formula = f"{get_operand_repr(n.left)} {n.op} {get_operand_repr(n.right)}"

        tasks_dict[idx] = {
            'name': f"{idx}[{n.op}]",
            'op': n.op,
            'formula': formula,
            'level': item['level'],
            'dur': OP_DURATIONS.get(n.op, 1),
            'deps': sorted(deps),
        }
    return tasks_dict


class TaskRuntime:
    def __init__(self, tid, info):
        self.id = tid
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
        busy_pes, busy_banks = {}, {}

        for t in tasks.values():
            if t.phase in ('READING', 'RUNNING', 'WAIT_WRITE', 'WRITING') and t.pe is not None:
                busy_pes[t.pe] = t
            if t.phase in ('READING', 'WRITING') and t.bank is not None:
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
                if t.bank:
                    b_cols[t.bank - 1] = t.read_label
                if t.pe:
                    p_cols[t.pe - 1] = t.read_label
            elif t.phase == 'RUNNING':
                if t.pe:
                    p_cols[t.pe - 1] = f"[{t.id}]"
            elif t.phase == 'WRITING':
                if t.bank:
                    b_cols[t.bank - 1] = f"W [{t.id}]"
                if t.pe:
                    p_cols[t.pe - 1] = f"W [{t.id}]"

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
    return history, tick


def evaluate_tree(tree_node, label, num_pes, num_banks, T1_base):
    tasks_dict = build_graph_dynamic(tree_node)
    history, Tp = simulate_accurate(tasks_dict, num_pes=num_pes, num_banks=num_banks)
    _, T1 = simulate_accurate(tasks_dict, num_pes=1, num_banks=num_banks)
    S = T1 / Tp
    E = S / num_pes
    S0 = T1_base / Tp
    return {
        'label': label,
        'expr': tree_node.to_infix(),
        'tree': tree_node,
        'ops': count_operations(tree_node),
        'height': get_tree_height(tree_node),
        'Tp': Tp,
        'T1': T1,
        'S': S,
        'E': E,
        'S0': S0,
        'history': history,
    }


def full_search_forms(expr_str, num_pes, num_banks, max_forms=64):
    raw_tree = Parser(tokenize(expr_str)).parse_add()
    _, T1_base = simulate_accurate(build_graph_dynamic(raw_tree), num_pes=1, num_banks=num_banks)

    candidates = []
    seen_trees = set()

    def add_tree(tree, label):
        key = repr(tree)
        if key not in seen_trees:
            seen_trees.add(key)
            candidates.append(evaluate_tree(tree, label, num_pes, num_banks, T1_base))

    add_tree(raw_tree, "0_INIT (як записано)")
    add_tree(build_balanced_tree(raw_tree, by_time=False), "ЛР2 (мін. висота)")
    add_tree(build_balanced_tree(raw_tree, by_time=True), "ЛР2 (мін. час)")

    queue = deque([(raw_tree, [])])
    visited_asts = {repr(raw_tree)}
    step = 1

    while queue and len(candidates) < max_forms:
        cur_ast, hist = queue.popleft()
        for nxt_ast, label in get_one_step_neighbors(cur_ast):
            ast_key = repr(nxt_ast)
            if ast_key not in visited_asts:
                visited_asts.add(ast_key)
                new_hist = hist + [label]
                add_tree(nxt_ast, f"ЛР4 №{step} ({','.join(new_hist)})")
                add_tree(build_balanced_tree(nxt_ast, by_time=False), f"ЛР4 №{step} ({','.join(new_hist)}) [мін. вис.]")
                add_tree(build_balanced_tree(nxt_ast, by_time=True), f"ЛР4 №{step} ({','.join(new_hist)}) [мін. час]")
                step += 1
                queue.append((nxt_ast, new_hist))

    candidates.sort(key=lambda x: (x['Tp'], x['ops'], x['height']))
    return candidates, T1_base


def beam_search_forms(expr_str, num_pes, num_banks, beam_width=3, max_depth=4):
    raw_tree = Parser(tokenize(expr_str)).parse_add()
    _, T1_base = simulate_accurate(build_graph_dynamic(raw_tree), num_pes=1, num_banks=num_banks)

    start_bal = build_balanced_tree(raw_tree, by_time=True)
    best_eval = evaluate_tree(start_bal, "Старт", num_pes, num_banks, T1_base)

    beam = [(raw_tree, best_eval['Tp'])]
    visited = {repr(raw_tree)}
    evaluated_count = 1

    for depth in range(max_depth):
        next_level = []
        for cur_ast, _ in beam:
            for nxt_ast, label in get_one_step_neighbors(cur_ast):
                ast_key = repr(nxt_ast)
                if ast_key not in visited:
                    visited.add(ast_key)
                    bal_tree = build_balanced_tree(nxt_ast, by_time=True)
                    ev = evaluate_tree(bal_tree, f"Глибина {depth + 1}", num_pes, num_banks, T1_base)
                    evaluated_count += 1
                    next_level.append((nxt_ast, ev))
                    if (ev['Tp'], ev['ops'], ev['height']) < (best_eval['Tp'], best_eval['ops'], best_eval['height']):
                        best_eval = ev

        if not next_level:
            break
        next_level.sort(key=lambda item: (item[1]['Tp'], item[1]['ops'], item[1]['height']))
        beam = [(ast, ev['Tp']) for ast, ev in next_level[:beam_width]]

    return best_eval, evaluated_count


def plot_gantt(best_res, num_pes, num_banks):
    history = best_res['history']
    Tp = best_res['Tp']
    fig, ax = plt.subplots(figsize=(14, 7))
    y_labels = [f"B{b}" for b in range(1, num_banks + 1)] + [f"P{p}" for p in range(1, num_pes + 1)]
    total_rows = len(y_labels)
    color_map = {'R': '#8ecae6', '[': '#a8dadc', 'W': '#ffb703'}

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
                dur = t - start_tick
                c_key = label[0] if label[0] in color_map else '['
                ax.barh(row_idx, dur, left=start_tick, height=0.7, color=color_map.get(c_key, '#cccccc'), edgecolor='black', linewidth=1)
                ax.text(start_tick + dur / 2, row_idx, label, ha='center', va='center', fontsize=8, fontweight='bold')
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
        patches.Patch(facecolor=color_map['W'], edgecolor='black', label="Write (W)"),
    ]
    ax.legend(handles=legend_patches, loc='lower right', framealpha=0.95)
    ax.set_title(
        f"Оптимальна форма: {best_res['expr']}\n"
        f"Tp = {Tp} т., T1 = {best_res['T1']} т., S = {best_res['S']:.3f}, E = {best_res['E'] * 100:.1f}%, S0 = {best_res['S0']:.3f}",
        fontsize=11,
        fontweight='bold',
        pad=12,
    )
    plt.tight_layout()
    plt.show()


def main():
    default_expr = "((a*b-2*a)+(b*c-c*2))/(d+e)+f*g"
    expr_in = input(f"Введіть арифметичний вираз [Enter = {default_expr}]: ").strip()
    expr_str = expr_in if expr_in else default_expr

    p_in = input("Кількість процесорів ПЕ [Enter = 5]: ").strip()
    b_in = input("Кількість банок пам'яті [Enter = 1]: ").strip()
    num_pes = int(p_in) if p_in else 5
    num_banks = int(b_in) if b_in else 1

    print("\n" + "=" * 110)
    print(f"ЛАБОРАТОРНА РОБОТА №6 (РГР): ВИБІР ОПТИМАЛЬНОГО ГРАФА ДЛЯ DATAFLOW ({num_pes} ПЕ, {num_banks} банок)")
    print("=" * 110)

    all_forms, T1_base = full_search_forms(expr_str, num_pes, num_banks)
    best = all_forms[0]
    init_form = next(f for f in all_forms if "0_INIT" in f['label'])

    print(f"\n1. ЗВЕДЕНА ТАБЛИЦЯ МОДЕЛЮВАННЯ ЕКВІВАЛЕНТНИХ ФОРМ (всього знайдено: {len(all_forms)}):")
    print("-" * 110)
    fmt = "{:<4s} | {:<32s} | {:^5s} | {:^5s} | {:^5s} | {:^5s} | {:^6s} | {:^7s} | {:^6s}"
    print(fmt.format("№", "Джерело / Правило", "Опер.", "Вис.", "Tp", "T1", "S", "E (%)", "S0"))
    print("-" * 110)
    for idx, f in enumerate(all_forms[:20], 1):
        print(fmt.format(
            str(idx), f['label'][:32], str(f['ops']), str(f['height']),
            str(f['Tp']), str(f['T1']), f"{f['S']:.3f}", f"{f['E'] * 100:.1f}%", f"{f['S0']:.3f}"
        ))
    if len(all_forms) > 20:
        print(f"... та ще {len(all_forms) - 20} форм ...")
    print("-" * 110)

    vars_list = sorted(set(re.findall(r'[a-zA-Z_]\w*', expr_str)))
    test_env = {v: random.uniform(1.5, 5.5) for v in vars_list}
    val_orig = eval_tree_numeric(init_form['tree'], test_env)
    val_best = eval_tree_numeric(best['tree'], test_env)
    is_eq = abs(val_orig - val_best) < 1e-6

    print(f"\n2. РЕЗУЛЬТАТ ВИБОРУ ОПТИМАЛЬНОЇ ФОРМИ:")
    print(f"   Початковий вираз:  {init_form['expr']}  (Tp = {init_form['Tp']} т., опер. = {init_form['ops']})")
    print(f"   Оптимальна форма:  {best['expr']}  (Tp = {best['Tp']} т., опер. = {best['ops']})")
    print(f"   Економія часу:     {init_form['Tp'] - best['Tp']} тактів ({(1 - best['Tp'] / init_form['Tp']) * 100:.1f}%)")
    print(f"   Числова перевірка: оригінал = {val_orig:.5f}, оптимум = {val_best:.5f} -> {'ЕКВІВАЛЕНТНІ' if is_eq else 'ПОМИЛКА'}")

    best_tasks = build_graph_dynamic(best['tree'])
    print("\n   Розбиття оптимальної форми на операції за ярусами:")
    print("   " + "-" * 72)
    cur_lvl = None
    for tid, info in best_tasks.items():
        if info['level'] != cur_lvl:
            cur_lvl = info['level']
            print(f"   --- ЯРУС {cur_lvl} ---")
        dep_str = f"залежить від {info['deps']}" if info['deps'] else "читає вхідні операнди з пам'яті"
        print(f"     Задача {info['name']:7s} = {info['formula']:<14s} | час = {info['dur']} т. | {dep_str}")
    print("   " + "-" * 72)

    beam_best, eval_cnt = beam_search_forms(expr_str, num_pes, num_banks, beam_width=3)
    print(f"\n3. ДОСЛІДЖЕННЯ НАПРАВЛЕНОГО ПОШУКУ (Beam Search, ширина = 3):")
    print(f"   Повний перебір оцінив графів:    {len(all_forms)} -> знайдено Tp = {best['Tp']} т.")
    print(f"   Направлений пошук оцінив графів: {eval_cnt} -> знайдено Tp = {beam_best['Tp']} т.")

    print(f"\n4. ДОСЛІДЖЕННЯ МАСШТАБОВАНОСТІ ОБРАНОЇ ФОРМИ (від 1 до 6 ПЕ при {num_banks} банках):")
    print("-" * 65)
    print(f"{'К-сть ПЕ':^10s} | {'Tp (тактів)':^13s} | {'Прискорення S':^15s} | {'Ефективність E':^15s}")
    print("-" * 65)
    for p_test in range(1, 7):
        _, tp_test = simulate_accurate(build_graph_dynamic(best['tree']), num_pes=p_test, num_banks=num_banks)
        s_test = best['T1'] / tp_test
        e_test = s_test / p_test
        print(f"{p_test:^10d} | {tp_test:^13d} | {s_test:^15.3f} | {e_test * 100:^14.1f}%")
    print("-" * 65)

    plot_gantt(best, num_pes, num_banks)


if __name__ == "__main__":
    main()