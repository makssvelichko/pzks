import re

class Node:
    def __init__(self, op, left=None, right=None, val=None):
        self.op = op  # '+', '-', '*', '/', або 'VAL'
        self.left = left
        self.right = right
        self.val = val

    def __repr__(self):
        if self.op == 'VAL':
            return str(self.val)
        return f"({self.left} {self.op} {self.right})"

def make_balanced_tree(nodes, op):
    if not nodes:
        return None
    cur = list(nodes)
    while len(cur) > 1:
        next_lvl = []
        for i in range(0, len(cur), 2):
            if i + 1 < len(cur):
                next_lvl.append(Node(op, cur[i], cur[i + 1]))
            else:
                next_lvl.append(cur[i])
        cur = next_lvl
    return cur[0]

def make_method2_tree(nodes, op_main, op_inv):
    if not nodes:
        return None
    cur = list(nodes)
    while len(cur) > 1:
        next_lvl = []
        # Перша пара завжди виконує основну операцію (наприклад, / або -)
        next_lvl.append(Node(op_main, cur[0], cur[1]))

        # Всі інші пари виконують дуальну операцію (* або +)
        i = 2
        while i < len(cur):
            if i + 1 < len(cur):
                next_lvl.append(Node(op_inv, cur[i], cur[i + 1]))
                i += 2
            else:
                next_lvl.append(cur[i])
                i += 1
        cur = next_lvl
    return cur[0]

def tokenize(expr):
    # Розбиття на токени з підтримкою унарного мінуса (0 - X).
    raw = re.findall(r'\d+\.\d+|\d+|[a-zA-Z_]\w*|[+\-*/()]', expr.replace(" ", ""))
    toks = []
    prev = '('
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
        # Побудова множення та послідовностей ділення за Способом 2
        first = self.parse_primary()
        mul_list = []
        div_list = []

        while self.look() in ('*', '/'):
            op = self.get_token()
            nxt = self.parse_primary()
            if op == '*':
                mul_list.append(nxt)
            else:
                div_list.append(nxt)

        if mul_list:
            first = make_balanced_tree([first] + mul_list, '*')
        if div_list:
            # Спосіб 2: (first / div1) / (div2 * div3) ...
            return make_method2_tree([first] + div_list, op_main='/', op_inv='*')
        return first

    def parse_add(self):
        # Побудова додавання та послідовностей віднімання за Способом 2
        first = self.parse_mul()
        pos_list = [first]
        neg_list = []

        while self.look() in ('+', '-'):
            op = self.get_token()
            nxt = self.parse_mul()
            if op == '+':
                pos_list.append(nxt)
            else:
                neg_list.append(nxt)

        if not neg_list:
            return make_balanced_tree(pos_list, '+')
        if len(pos_list) == 1:
            # Чистий ланцюжок віднімання: (A - B) - (C + D) ...
            return make_method2_tree(pos_list + neg_list, op_main='-', op_inv='+')

        left = make_balanced_tree(pos_list, '+')
        right = make_balanced_tree(neg_list, '+')
        return Node('-', left, right)

def is_num_node(n):
    if not n or n.op != 'VAL':
        return False
    try:
        float(n.val)
        return True
    except ValueError:
        return False

def get_num_val(n):
    return float(n.val)

def is_zero_node(n):
    return is_num_node(n) and abs(get_num_val(n)) < 1e-9

def is_one_node(n):
    return is_num_node(n) and abs(get_num_val(n) - 1.0) < 1e-9

def collect_variables(node):
    if not node:
        return set()
    if node.op == 'VAL':
        try:
            float(node.val)
            return set()
        except ValueError:
            return {node.val}
    return collect_variables(node.left) | collect_variables(node.right)

def simplify_ast(node, has_vars=True):
    if not node or node.op == 'VAL':
        return node

    node.left = simplify_ast(node.left, has_vars)
    node.right = simplify_ast(node.right, has_vars)

    # 0 - (0 - X) -> X
    if node.op == '-' and is_zero_node(node.left):
        if node.right.op == '-' and is_zero_node(node.right.left):
            return node.right.right

    if node.op == '*':
        if is_zero_node(node.left) or is_zero_node(node.right):
            return Node('VAL', val='0')
        if is_one_node(node.left):
            return node.right
        if is_one_node(node.right):
            return node.left

    if node.op == '/':
        if is_one_node(node.right):
            return node.left
        if is_zero_node(node.left) and not is_zero_node(node.right):
            return Node('VAL', val='0')

    if node.op == '+':
        if is_zero_node(node.left):
            return node.right
        if is_zero_node(node.right):
            return node.left

    if node.op == '-':
        if is_zero_node(node.right):
            return node.left

    if has_vars and is_num_node(node.left) and is_num_node(node.right):
        l_v = get_num_val(node.left)
        r_v = get_num_val(node.right)
        if node.op == '+':
            res = l_v + r_v
        elif node.op == '-':
            res = l_v - r_v
        elif node.op == '*':
            res = l_v * r_v
        elif node.op == '/':
            if abs(r_v) < 1e-9:
                return node
            res = l_v / r_v
        else:
            return node
        formatted = int(res) if res.is_integer() else round(res, 6)
        return Node('VAL', val=str(formatted))

    return node


def remove_brackets_ast(node, current_sign=1):
    if not node:
        return []
    if node.op == '+':
        return remove_brackets_ast(node.left, current_sign) + remove_brackets_ast(node.right, current_sign)
    elif node.op == '-':
        return remove_brackets_ast(node.left, current_sign) + remove_brackets_ast(node.right, -current_sign)
    else:
        return [(current_sign, node)]


def flatten_and_rebuild_tree(node):
    # Перебудова дерева після розкриття дужок із застосуванням Способу 2
    items = remove_brackets_ast(node, 1)
    if not items:
        return node

    filtered_items = [(sign, item) for sign, item in items if not is_zero_node(item)]
    if not filtered_items:
        return Node('VAL', val='0')

    has_vars = bool(collect_variables(node))

    if has_vars:
        const_sum = 0.0
        var_items = []
        has_consts = False
        for sign, item in filtered_items:
            if is_num_node(item):
                const_sum += sign * get_num_val(item)
                has_consts = True
            else:
                var_items.append((sign, item))

        if has_consts and abs(const_sum) > 1e-9:
            val_rounded = int(const_sum) if const_sum.is_integer() else round(const_sum, 6)
            if const_sum > 0:
                var_items.append((1, Node('VAL', val=str(val_rounded))))
            else:
                var_items.append((-1, Node('VAL', val=str(abs(val_rounded)))))
        elif has_consts and not var_items:
            return Node('VAL', val='0')

        filtered_items = var_items

    positives = [item for sign, item in filtered_items if sign == 1]
    negatives = [item for sign, item in filtered_items if sign == -1]

    if not negatives:
        return make_balanced_tree(positives, '+') if positives else Node('VAL', val='0')
    if not positives:
        return Node('-', Node('VAL', val='0'), make_balanced_tree(negatives, '+'))

    # Застосування Способу 2, якщо маємо 1 позитивний терм і ланцюг віднімань
    if len(positives) == 1:
        return make_method2_tree(positives + negatives, op_main='-', op_inv='+')

    left = make_balanced_tree(positives, '+')
    right = make_balanced_tree(negatives, '+')
    return Node('-', left, right)

def eval_const_expr(node, var_bindings=None):
    if not node:
        return 0, False
    if node.op == 'VAL':
        try:
            return float(node.val), True
        except ValueError:
            if var_bindings and node.val in var_bindings:
                return float(var_bindings[node.val]), True
            return None, False

    left_val, l_ok = eval_const_expr(node.left, var_bindings)
    right_val, r_ok = eval_const_expr(node.right, var_bindings)

    if l_ok and r_ok:
        if node.op == '+': return left_val + right_val, True
        if node.op == '-': return left_val - right_val, True
        if node.op == '*': return left_val * right_val, True
        if node.op == '/':
            if abs(right_val) < 1e-9:
                return 0, False
            return left_val / right_val, True
    return None, False

def find_zero_div_ast(node):
    # Пошук ділення на 0 (константного та символьного)
    errors = []

    def check_node(n):
        if not n or n.op == 'VAL':
            return
        if n.op == '/':
            denom = n.right
            val, ok = eval_const_expr(denom)
            if ok and abs(val) < 1e-9:
                errors.append(f"Некоректний терм '{n}': знаменник '{denom}' обчислюється в 0.")
            else:
                vars_in_denom = collect_variables(denom)
                if vars_in_denom:
                    test_cases = [{v: 2.718 for v in vars_in_denom}, {v: 7.13 for v in vars_in_denom}]
                    is_zero = True
                    for tc in test_cases:
                        t_val, t_ok = eval_const_expr(denom, tc)
                        if not t_ok or abs(t_val) > 1e-7:
                            is_zero = False
                            break
                    if is_zero:
                        errors.append(
                            f"Некоректний терм '{n}': знаменник '{denom}' тотожно рівний 0 при будь-яких значеннях змінних.")
        check_node(n.left)
        check_node(n.right)

    check_node(node)
    return errors


def calculate_levels(node):
    # Розподіл операцій за ярусами (ASAP)
    levels = {}

    def get_height(n):
        if not n or n.op == 'VAL':
            return 0
        h = max(get_height(n.left), get_height(n.right)) + 1
        levels.setdefault(h, []).append(f"({n.left} {n.op} {n.right})")
        return h

    total_h = get_height(node)
    return total_h, levels

def process_expression(expr_str):
    tokens = tokenize(expr_str)
    tree = Parser(tokens).parse_add()

    zero_errors = find_zero_div_ast(tree)
    if zero_errors:
        return None, zero_errors

    has_vars = bool(collect_variables(tree))
    tree = simplify_ast(tree, has_vars)
    tree = flatten_and_rebuild_tree(tree)

    return tree, []


tests = [
    {"id": "М1", "group": "Зелена", "expr": "a+b+c+d+e+f+g+h", "note": "Паралельність додавання"},
    {"id": "М2", "group": "Зелена", "expr": "a-b-c-d-e-f-g-h", "note": "Розпаралелювання віднімання (Спосіб 2)"},
    {"id": "М3", "group": "Зелена", "expr": "a/b/c/d/e/f/g/h", "note": "Розпаралелювання ділення (Спосіб 2)"},
    {"id": "М4", "group": "Зелена", "expr": "a*(b-4) - 2*b*c - c*d - a*c*d/e/f/g - g-h-i-j",
     "note": "Пріоритетність операцій"},
    {"id": "P1", "group": "Жовта", "expr": "a+(b+c+d+(e+f)+g)+h", "note": "Розкриття дужок з '+'"},
    {"id": "P2", "group": "Жовта", "expr": "a-((b-c-d)-(e-f)-g)-h", "note": "Розкриття дужок з '-'"},
    {"id": "E1", "group": "Синя", "expr": "5040/8/7/6/5/4/3/2", "note": "Чисельний розрахунок (= 0.125)"},
    {"id": "E2", "group": "Синя", "expr": "10-9-8-7-6-5-4-3-2-1", "note": "Чисельний розрахунок (= -35)"},
    {"id": "E3", "group": "Синя", "expr": "64-(32-16)-8-(4-2-1)", "note": "Чисельний розрахунок (= 39)"},
    {"id": "S1", "group": "Червона", "expr": "-(-i)/1.0 + 0 - 0*k*h + 2 - 4.8/2 + 1*e/2",
     "note": "Спрощення виразу"},
    {"id": "S2", "group": "Червона", "expr": "a*2/0 + b/(b+b*0-1*b) - 1/(c*2*4.76*(1-2+1))",
     "note": "Виявлення ділення на 0"},
{"id": "S2", "group": "Червона", "expr": "(a-b)+c/d/e - h+g-q-t",
     "note": "Виявлення ділення на 0"}
]

if __name__ == "__main__":
    for t in tests:
        print(f"[{t['group'].upper()}] ТЕСТ {t['id']}: {t['expr']}")
        print(f"Опис: {t['note']}")

        tree, errors = process_expression(t['expr'])

        if errors:
            print(f" -> Знайдено {len(errors)} помилок ділення на 0:")
            for err in errors:
                print(f"    [X] {err}")
            print("-" * 65)
            continue

        print(f" -> Дерево паралельної форми: {tree}")

        height, levels = calculate_levels(tree)
        print(f" -> Висота дерева паралельної форми: {height}")
        for lvl in sorted(levels.keys()):
            ops = levels[lvl]
            print(f"    Ярус {lvl} (ширина = {len(ops)}): {', '.join(ops)}")

        val, ok = eval_const_expr(tree)
        if ok:
            print(f" -> Числовий результат обчислення: {val}")

        print("-" * 65)