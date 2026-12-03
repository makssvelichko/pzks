import re
from collections import deque


class Node:
    def __init__(self, op, left=None, right=None, val=None, args=None):
        self.op = op      # '+', '-', '*', '/', 'VAL', 'FUNC'
        self.left = left
        self.right = right
        self.val = val
        self.args = args or []

    def __repr__(self):
        if self.op == 'VAL':
            return str(self.val)
        if self.op == 'FUNC':
            return f"{self.val}({', '.join(repr(a) for a in self.args)})"
        return f"({self.left} {self.op} {self.right})"

    def to_infix(self, parent_prec=0, is_right=False):
        if self.op == 'VAL':
            return str(self.val)
        if self.op == 'FUNC':
            return f"{self.val}({', '.join(a.to_infix() for a in self.args)})"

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
    if node.op == 'FUNC':
        return (max(get_tree_height(a) for a in node.args) if node.args else 0) + 1
    if node.op == '-' and node.left.op == 'VAL' and node.left.val == '0':
        return get_tree_height(node.right)
    return max(get_tree_height(node.left), get_tree_height(node.right)) + 1


def count_operations(node):
    if not node or node.op == 'VAL':
        return 0
    if node.op == 'FUNC':
        return sum(count_operations(a) for a in node.args) + 1
    if node.op == '-' and node.left.op == 'VAL' and node.left.val == '0':
        return count_operations(node.right)
    return 1 + count_operations(node.left) + count_operations(node.right)


def calculate_levels(node):
    levels = {}

    def _h(n):
        if not n or n.op == 'VAL':
            return 0
        if n.op == 'FUNC':
            h_args = max((_h(a) for a in n.args), default=0)
            h = h_args + 1
            levels.setdefault(h, []).append(f"{n.val}({', '.join(a.to_infix() for a in n.args)})")
            return h
        if n.op == '-' and n.left.op == 'VAL' and n.left.val == '0':
            return _h(n.right)
        h = max(_h(n.left), _h(n.right)) + 1
        levels.setdefault(h, []).append(f"({n.left.to_infix()} {n.op} {n.right.to_infix()})")
        return h

    total_h = _h(node)
    return total_h, levels


def tokenize(expr):
    raw = re.findall(r'\d+\.\d+|\d+|[a-zA-Z_]\w*|[+\-*/(),]', expr.replace(" ", ""))
    toks = []
    prev = '('
    for t in raw:
        if t == '-' and prev in ('(', '+', '-', '*', '/', ','):
            toks.extend(['0', '-'])
        elif t == '+' and prev in ('(', '+', '-', '*', '/', ','):
            continue
        else:
            toks.append(t)
        prev = t
    return toks


class SequentialParser:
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
        if self.look() == '(':
            self.get_token()
            args = []
            if self.look() != ')':
                args.append(self.parse_add())
                while self.look() == ',':
                    self.get_token()
                    args.append(self.parse_add())
            if self.look() == ')':
                self.get_token()
            return Node('FUNC', val=t, args=args)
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


def build_balanced_parallel_tree(node):
    """Будує збалансоване паралельне дерево для отриманої форми виразу."""
    if not node or node.op == 'VAL':
        return node

    if node.op == 'FUNC':
        return Node('FUNC', val=node.val, args=[build_balanced_parallel_tree(a) for a in node.args])

    if node.op in ('*', '/'):
        factors = extract_mul_factors(node, False)
        nums = [build_balanced_parallel_tree(f) for is_d, f in factors if not is_d]
        dens = [build_balanced_parallel_tree(f) for is_d, f in factors if is_d]

        def _bal_mul(items):
            if not items:
                return Node('VAL', val='1')
            pool = list(items)
            while len(pool) > 1:
                pool.sort(key=lambda n: (get_tree_height(n), n.to_infix()))
                l = pool.pop(0)
                r = pool.pop(0)
                pool.append(Node('*', l, r))
            return pool[0]

        num_t = _bal_mul(nums)
        if not dens:
            return num_t
        den_t = _bal_mul(dens)
        return Node('/', num_t, den_t)

    if node.op in ('+', '-'):
        raw_terms = extract_add_terms(node, 1)
        pool = [(s, build_balanced_parallel_tree(t)) for s, t in raw_terms]
        while len(pool) > 1:
            pool.sort(key=lambda item: (get_tree_height(item[1]), 0 if item[0] == 1 else 1, item[1].to_infix()))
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
    """Ключ сортування множників усередині терма: змінні -> константи -> дужки."""
    if f_str.startswith('('):
        return (2, f_str)
    if f_str[0].isdigit():
        return (1, f_str)
    return (0, f_str)


class SignedTerm:
    def __init__(self, sign, nums, dens):
        self.sign = sign          # +1 або -1
        self.nums = list(nums)    # список множників чисельника (рядки)
        self.dens = list(dens)    # список дільників знаменника (рядки)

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


def parse_to_signed_terms(expr_str):
    tokens = tokenize(expr_str)
    ast = SequentialParser(tokens).parse_add()
    raw = extract_add_terms(ast, 1)
    terms = []
    for s, t_node in raw:
        factors = extract_mul_factors(t_node, False)
        nums = []
        dens = []
        for is_div, f_node in factors:
            if f_node.op in ('+', '-'):
                inner_clean = f_node.to_infix().replace(" ", "")
                f_str = f"({inner_clean})"
            else:
                f_str = f_node.to_infix().replace(" ", "")
            if not is_div:
                nums.append(f_str)
            else:
                dens.append(f_str)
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


def normalize_selected_group(selected):
    for st in selected:
        st.normalize()
    selected.sort(key=lambda st: (
        1 if (st.nums and st.nums[0][0].isdigit()) or not st.nums else 0,
        st.to_str()
    ))

    group_sign = 1
    if selected[0].sign == -1:
        group_sign = -1
        for st in selected:
            st.sign *= -1

    return selected, group_sign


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

    def _cand_priority(item):
        k_type, k_val, idxs = item
        is_paren = 0 if k_val.startswith('(') else 1
        is_number = 1 if k_val[0].isdigit() else 0
        return (-len(idxs), is_paren, is_number, 0 if k_type == 'div' else 1, k_val)

    cands.sort(key=_cand_priority)
    return cands


def factor_single_step(terms, f_type, f_val, deep_inner=False):
    target_idxs = [
        i for i, t in enumerate(terms)
        if (f_type == 'mul' and f_val in t.nums) or (f_type == 'div' and f_val in t.dens)
    ]
    if len(target_idxs) < 2:
        return terms, False

    selected = []
    remaining = []
    insert_pos = target_idxs[0]

    for i, t in enumerate(terms):
        if i in target_idxs:
            tc = t.copy()
            if f_type == 'mul':
                tc.nums.remove(f_val)
            else:
                tc.dens.remove(f_val)
            selected.append(tc)
        else:
            remaining.append((i, t.copy()))

    selected, group_sign = normalize_selected_group(selected)

    if deep_inner:
        selected = recursive_inner_factor(selected)
        selected, extra_sign = normalize_selected_group(selected)
        group_sign *= extra_sign

    inner_expr = f"({terms_to_expr_str(selected, compact=True)})"

    if f_type == 'mul':
        new_term = SignedTerm(group_sign, [f_val, inner_expr], [])
    else:
        new_term = SignedTerm(group_sign, [inner_expr], [f_val])
    new_term.normalize()

    result_terms = []
    inserted = False
    for orig_i, r_term in remaining:
        if not inserted and orig_i > insert_pos:
            result_terms.append(new_term)
            inserted = True
        result_terms.append(r_term)
    if not inserted:
        result_terms.append(new_term)

    return result_terms, True


def recursive_inner_factor(terms):
    cur = [t.copy() for t in terms]
    while True:
        cands = find_common_candidates(cur)
        if not cands:
            break
        f_type, f_val, _ = cands[0]
        cur, ok = factor_single_step(cur, f_type, f_val, deep_inner=True)
        if not ok:
            break
    return cur

def format_readable_expr(expr_s):
    toks = tokenize(expr_s)
    ast = SequentialParser(toks).parse_add()
    return ast.to_infix()


def generate_associative_forms_graph(expr_str):
    base_terms = parse_to_signed_terms(expr_str)

    forms = []
    seen_exprs = set()

    def register_form(terms_list, code, desc):
        raw_s = terms_to_expr_str(terms_list)
        toks = tokenize(raw_s)
        raw_tree = SequentialParser(toks).parse_add()
        pretty_s = raw_tree.to_infix()
        norm = pretty_s.replace(" ", "")

        if norm in seen_exprs:
            return
        seen_exprs.add(norm)

        eval_tree = build_balanced_parallel_tree(raw_tree)
        h, levels = calculate_levels(eval_tree)
        ops_cnt = count_operations(eval_tree)

        forms.append({
            "expr": pretty_s,
            "code": code,
            "desc": desc,
            "height": h,
            "ops": ops_cnt,
            "tree": repr(eval_tree),
            "levels": levels
        })

    # Початкова форма
    register_form(base_terms, "0_INIT", "Початкова форма (паралельне дерево без винесення)")

    queue = deque([(base_terms, [])])
    visited_states = set()
    step_counter = 1

    MAX_BFS_STATES = 30

    while queue and len(forms) < MAX_BFS_STATES:
        cur_terms, history = queue.popleft()
        cands = find_common_candidates(cur_terms)

        for f_type, f_val, _ in cands:
            next_terms, ok = factor_single_step(cur_terms, f_type, f_val, deep_inner=False)
            if not ok:
                continue

            next_str = terms_to_expr_str(next_terms, compact=True)
            if next_str not in visited_states:
                visited_states.add(next_str)

                clean_label = f_val.strip("()")
                new_hist = history + [clean_label]
                level_num = len(new_hist)
                code_str = f"{step_counter}A({','.join(new_hist)})"

                if level_num == 1:
                    action_desc = f"Крок рівня 1: винесли {'множник' if f_type == 'mul' else 'знаменник'} {f_val}"
                else:
                    action_desc = f"Крок рівня {level_num}: послідовне винесення [{', '.join(new_hist)}]"

                register_form(next_terms, code_str, action_desc)
                step_counter += 1
                queue.append((next_terms, new_hist))

            deep_step_terms, ok_deep = factor_single_step(cur_terms, f_type, f_val, deep_inner=True)
            if ok_deep:
                deep_step_str = terms_to_expr_str(deep_step_terms, compact=True)
                if deep_step_str not in visited_states:
                    visited_states.add(deep_step_str)
                    clean_label = f_val.strip("()")
                    new_hist = history + [f"{clean_label}*"]
                    code_str = f"{step_counter}A({','.join(new_hist)})"
                    action_desc = f"Винесення {f_val} + внутрішнє групування в дужках"
                    register_form(deep_step_terms, code_str, action_desc)
                    step_counter += 1
                    queue.append((deep_step_terms, new_hist))

    deep_terms = recursive_inner_factor(base_terms)
    register_form(deep_terms, f"{step_counter}A_DEEP_FULL", "Повне рекурсивне багаторівневе згортання (всі рівні)")

    return forms


TESTS_LAB4 = [
    ("А1", "a*b+a*c+b*c", "Винесення спільного множника з пари доданків"),
    ("А2", "a*(b-2)+c*(b-2)", "Винесення спільної дужки (b-2)"),
    ("А3", "a*b-2*a+b*c-c*2", "Двоетапне групування полінома -> (b-2)*(a+c)"),
    ("А4", "a/b-c/b+2/b", "Винесення спільного знаменника 1/b"),
    ("А5", "a/(b-1)-c/(b-1)+2/(b-1)-t", "Винесення спільного виразу знаменника 1/(b-1)"),
    ("А6", "a-b*k+b*t-f*f*5.9+f*q+g*f*5.9-g*q-f/(d+q-w)-g/(d+q-w)", "Комбіноване групування множників і знаменників"),
    ("А7", "a-b*k+b*t-b*f*f*5.9+b*f*q+b*g*f*5.9-b*g*q-b*w/p+b*y*m/p-b*y/p-x*x/(d+q-w)+3*x/(d+q-w)+3*x/(d+q-w)+3*3/(d+q-w)", "Багатоярусне вкладене винесення за дужки")
]


def print_test_report(tid, expr, note=""):
    print(f"\n{'-' * 90}")
    print(f" ТЕСТ {tid}: {expr}")
    if note:
        print(f" Опис: {note}")
    print(f"{'-' * 90}")

    forms = generate_associative_forms_graph(expr)
    init_form = forms[0]

    best_form = min(forms, key=lambda x: (x["height"], x["ops"], len(x["expr"])))
    min_ops_form = min(forms, key=lambda x: (x["ops"], x["height"], len(x["expr"])))

    print(f"\n[+] Побудовано множину еквівалентних форм за асоціативним законом (всього: {len(forms)}):\n")
    for idx, f in enumerate(forms, 1):
        badges = []
        if f is best_form:
            badges.append("[МІН. ВИСОТА]")
        if f is min_ops_form and f is not best_form:
            badges.append("[МІН. ОПЕРАЦІЙ]")
        elif f is min_ops_form and f is best_form:
            badges[-1] = "[ОПТИМАЛЬНА: МІН. ВИСОТА ТА ОПЕРАЦІЙ]"

        badge_str = " " + " ".join(badges) if badges else ""
        print(f"  {idx:2d}) {f['expr']}")
        print(f"      ::: Код: {f['code']} | {f['desc']}")
        print(f"      ::: Висота дерева: {f['height']} | Кількість операцій: {f['ops']}{badge_str}\n")

    print("-" * 90)
    print(f"ДЕТАЛЬНИЙ АНАЛІЗ ОПТИМАЛЬНОЇ ЗА ВИСОТОЮ ФОРМИ ДЛЯ ТЕСТУ [{tid}]:")
    print(f"  Аналітичний запис:   {best_form['expr']}")
    print(f"  Код переходу:        {best_form['code']}")
    print(f"  Дерево парал. форми: {best_form['tree']}")
    print(f"  Зміна висоти дерева: {init_form['height']}  ->  {best_form['height']}")
    print(f"  Скорочення операцій: {init_form['ops']}  ->  {best_form['ops']} (економія {init_form['ops'] - best_form['ops']} оп.)")
    if min_ops_form is not best_form:
        print(f"  Максимальне згортання ({min_ops_form['code']}): {min_ops_form['expr']} "
              f"[Висота: {min_ops_form['height']}, Операцій: {min_ops_form['ops']}]")
    print("  Розподіл за ярусами:")
    for lvl in sorted(best_form["levels"].keys()):
        ops = best_form["levels"][lvl]
        print(f"    Ярус {lvl} (ширина = {len(ops)}): {', '.join(ops)}")
    print("-" * 90)


def main():
    print(" ЛАБОРАТОРНА РОБОТА №4: ВИЗНАЧЕННЯ МНОЖИНИ ЕКВІВАЛЕНТНИХ ФОРМ (АСОЦІАТИВНИЙ ЗАКОН)")
    print("Оберіть режим роботи:")
    print("  1 - Запустити всі тести з методички (А1 - А7)")
    print("  2 - Ввести власний арифметичний вираз")

    choice = input("\nВаш вибір (Enter = 1): ").strip()
    if choice == '2':
        user_expr = input("\nВведіть вираз:\n> ").strip()
        if user_expr:
            print_test_report("ВЛАСНИЙ", user_expr)
    else:
        for tid, expr, note in TESTS_LAB4:
            print_test_report(tid, expr, note)


if __name__ == "__main__":
    main()