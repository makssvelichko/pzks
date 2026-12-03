import re
from itertools import permutations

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
    return max(get_tree_height(node.left), get_tree_height(node.right)) + 1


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


def collect_add_terms(node, sign=1):
    if node.op == '+':
        return collect_add_terms(node.left, sign) + collect_add_terms(node.right, sign)
    elif node.op == '-':
        if node.left.op == 'VAL' and node.left.val == '0':
            return collect_add_terms(node.right, -sign)
        return collect_add_terms(node.left, sign) + collect_add_terms(node.right, -sign)
    return [(sign, node)]


def collect_mul_factors(node, is_div=False):
    if node.op == '*':
        return collect_mul_factors(node.left, is_div) + collect_mul_factors(node.right, is_div)
    elif node.op == '/':
        return collect_mul_factors(node.left, is_div) + collect_mul_factors(node.right, not is_div)
    return [(is_div, node)]


def terms_to_analytic_str(signed_terms):
    parts = []
    for idx, (s, n) in enumerate(signed_terms):
        s_str = n.to_infix(1)
        if idx == 0:
            parts.append(s_str if s == 1 else f"-{s_str}")
        else:
            parts.append(f"+ {s_str}" if s == 1 else f"- {s_str}")
    return " ".join(parts)


def build_sequential_from_signed(signed_terms):
    if not signed_terms:
        return Node('VAL', val='0')
    first_s, first_n = signed_terms[0]
    cur = first_n if first_s == 1 else Node('-', Node('VAL', val='0'), first_n)
    for s, n in signed_terms[1:]:
        op = '+' if s == 1 else '-'
        cur = Node(op, cur, n)
    return cur


def build_parallel_commutative_tree(signed_terms):
    if not signed_terms:
        return Node('VAL', val='0')

    pool = list(signed_terms)
    while len(pool) > 1:
        pool.sort(key=lambda item: (get_tree_height(item[1]), 0 if item[0] == 1 else 1, item[1].to_infix()))
        s1, n1 = pool.pop(0)
        s2, n2 = pool.pop(0)

        if s1 == 1 and s2 == 1:
            combined = (1, Node('+', n1, n2))
        elif s1 == 1 and s2 == -1:
            combined = (1, Node('-', n1, n2))
        elif s1 == -1 and s2 == 1:
            combined = (1, Node('-', n2, n1))
        else:
            combined = (-1, Node('+', n1, n2))

        pool.append(combined)

    final_s, final_n = pool[0]
    if final_s == -1:
        return Node('-', Node('VAL', val='0'), final_n)
    return final_n


def build_huffman_mul(nodes):
    if not nodes:
        return Node('VAL', val='1')
    pool = list(nodes)
    while len(pool) > 1:
        pool.sort(key=lambda n: (get_tree_height(n), n.to_infix()))
        l = pool.pop(0)
        r = pool.pop(0)
        pool.append(Node('*', l, r))
    return pool[0]


def optimize_node_recursive(node, deep=True):
    if not node or node.op == 'VAL':
        return node, str(node.val)

    if node.op == 'FUNC':
        new_args = []
        new_arg_strs = []
        for a in node.args:
            opt_a, str_a = optimize_node_recursive(a, deep) if deep else (a, a.to_infix())
            new_args.append(opt_a)
            new_arg_strs.append(str_a)
        res_node = Node('FUNC', val=node.val, args=new_args)
        return res_node, f"{node.val}({', '.join(new_arg_strs)})"

    if node.op in ('*', '/'):
        factors = collect_mul_factors(node, False)
        nums = []
        dens = []
        for is_d, f in factors:
            opt_f, _ = optimize_node_recursive(f, deep) if deep else (f, f.to_infix())
            if not is_d:
                nums.append(opt_f)
            else:
                dens.append(opt_f)

        nums.sort(key=lambda n: (get_tree_height(n), n.to_infix()))
        dens.sort(key=lambda n: (get_tree_height(n), n.to_infix()))

        num_tree = build_huffman_mul(nums)
        if not dens:
            return num_tree, num_tree.to_infix()
        den_tree = build_huffman_mul(dens)
        res = Node('/', num_tree, den_tree)
        return res, res.to_infix()

    if node.op in ('+', '-'):
        raw_terms = collect_add_terms(node, 1)
        opt_terms = []
        for s, t in raw_terms:
            if deep:
                opt_t, _ = optimize_node_recursive(t, True)
            else:
                opt_t = t
            opt_terms.append((s, opt_t))

        opt_terms.sort(key=lambda item: (get_tree_height(item[1]), 0 if item[0] == 1 else 1, item[1].to_infix()))
        analytic_str = terms_to_analytic_str(opt_terms)
        par_tree = build_parallel_commutative_tree(opt_terms)
        return par_tree, analytic_str

    return node, node.to_infix()

def generate_commutative_equivalent_forms(expr_str):
    tokens = tokenize(expr_str)
    initial_tree = SequentialParser(tokens).parse_add()
    raw_terms = collect_add_terms(initial_tree, 1)

    forms = []
    seen = set()

    def add_candidate(tree_node, analytic_expr, code, desc):
        norm_key = repr(tree_node)
        if norm_key not in seen:
            seen.add(norm_key)
            h, levels = calculate_levels(tree_node)
            forms.append({
                "expr": analytic_expr,
                "tree": repr(tree_node),
                "code": code,
                "desc": desc,
                "height": h,
                "levels": levels
            })

    add_candidate(initial_tree, terms_to_analytic_str(raw_terms), "0_INIT", "Початкова послідовна форма (без змін)")
    if len(raw_terms) <= 4:
        step = 1
        for p in permutations(raw_terms):
            if p[0][0] == -1 and any(s == 1 for s, _ in p):
                continue
            p_str = terms_to_analytic_str(p)
            seq_t = build_sequential_from_signed(p)
            add_candidate(seq_t, p_str, f"1K_PERM_{step}", f"Комутативна перестановка (послідовна): {p_str}")
            if len(p) >= 3:
                s1, n1 = p[0]
                s2, n2 = p[1]
                first_pair = (1, Node('+' if s2 == 1 else '-', n1, n2))
                rest = [first_pair] + list(p[2:])
                par_t = build_sequential_from_signed(rest)
                add_candidate(par_t, p_str, f"2K_PAR_{step}", f"Комутативна перестановка + паралельне групування: {p_str}")
            step += 1
    else:
        top_sorted = sorted(raw_terms, key=lambda item: (get_tree_height(item[1]), 0 if item[0] == 1 else 1, item[1].to_infix()))
        top_str = terms_to_analytic_str(top_sorted)
        seq_top = build_sequential_from_signed(top_sorted)
        add_candidate(seq_top, top_str, "1K_TOP_SEQ", "Перестановка простих термів на початок (лінійне дерево)")

        tree_top_only, str_top_only = optimize_node_recursive(initial_tree, deep=False)
        add_candidate(tree_top_only, str_top_only, "2K_TOP_PAR", "Комутативне балансування верхнього рівня (без вкладених дужок)")

    full_opt_tree, full_opt_str = optimize_node_recursive(initial_tree, deep=True)
    add_candidate(full_opt_tree, full_opt_str, "3K_FULL_OPT", "Повна рекурсивна комутативна оптимізація (всі рівні та дужки)")

    forms.sort(key=lambda x: (x["height"], len(x["expr"])))
    return forms

TESTS_LAB3 = [
    ("Приклад з методички", "a + b*c + d"),
    ("К1", "a-b*c+k"),
    ("К2", "A - B*c - L*k*2 + D*t/d*y - H + Q*3 - J*(w-1)/r + P"),
    ("К3", "A-B*c-J*(d*t*j-u*t+c*r-1+w-k/q+m*(n-k*s+z*(y+u*p-y/r-5)+x+t/2))/r+P"),
    ("К4", "a + b*c + d + e*f*g + h*i + j*(k + L + m*(n-p*q+r) - s*t)"),
    ("К5", "exp(sin(a+b/2-pi)+a*cos(a*pi+b*pi/3-w+k*t)-5+log(2.72)/T-1)+2048+a+b*c+log(t-1)-2*log(Q)-8*d/dt*exp(t/2+H)-sin(a)/cos(a)")
]

def main():
    print(" ЛАБОРАТОРНА РОБОТА №3: ВИЗНАЧЕННЯ МНОЖИНИ ЕКВІВАЛЕНТНИХ ФОРМ (КОМУТАТИВНИЙ ЗАКОН)")

    for tid, expr in TESTS_LAB3:
        print(f"\n{'-' * 85}")
        print(f" ТЕСТ: {tid}  |  Вхідний вираз: {expr}")
        print(f"{'-' * 85}")

        forms = generate_commutative_equivalent_forms(expr)
        print(f"\n[+] Згенеровано множину еквівалентних форм (всього: {len(forms)}):")

        for idx, f in enumerate(forms, 1):
            is_best = "[МІНІМАЛЬНА ВИСОТА]" if f["height"] == forms[0]["height"] else ""
            print(f"\n--- Форма #{idx} [{f['code']}]{is_best} ---")
            print(f"  Опис:               {f['desc']}")
            print(f"  Аналітичний вигляд: {f['expr']}")
            print(f"  Дерево парал. форми:{f['tree']}")
            print(f"  Висота дерева:      {f['height']}")
            print("  Яруси обчислень:")
            for lvl in sorted(f["levels"].keys()):
                print(f"    Ярус {lvl} (ширина = {len(f['levels'][lvl])}): {', '.join(f['levels'][lvl])}")

        best = forms[0]
        init = next((item for item in forms if item["code"] == "0_INIT"), forms[-1])
        print("\n" + "-" * 60)
        print(f"ПІДСУМОК ОПТИМІЗАЦІЇ ДЛЯ ТЕСТУ [{tid}]:")
        print(f"  Початкова висота (0_INIT):        {init['height']}")
        print(f"  Мінімальна висота ({best['code']}): {best['height']}")
        print(f"  Скорочення критичного шляху:      {init['height']} -> {best['height']} (прискорення {init['height'] / best['height']:.2f}x)")
        print(f"  Оптимальна еквівалентна форма:    {best['expr']}")
        print("-" * 60)

if __name__ == "__main__":
    main()