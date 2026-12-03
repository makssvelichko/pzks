STATE_OPERAND = 0
STATE_OPERATOR = 1

def analyze_expression(expr):
    errors = []
    tokens = []

    i = 0
    n = len(expr)

    while i < n:
        ch = expr[i]

        if ch.isspace():
            i += 1
            continue

        if i + 1 < n and expr[i:i+2] in ("**", "//"):
            tokens.append(('OP', expr[i:i+2], i))
            i += 2
            continue

        if ch in "+-*/%^":
            tokens.append(('OP', ch, i))
            i += 1
            continue

        if ch in "()[]":
            tokens.append(('BRACKET', ch, i))
            i += 1
            continue

        if ch == ',':
            tokens.append(('COMMA', ch, i))
            i += 1
            continue

        if ch in ('"', "'"):
            quote = ch
            start_pos = i
            i += 1
            while i < n and expr[i] != quote:
                i += 1
            if i < n:
                i += 1
            errors.append((start_pos, f"Рядкові константи не підтримуються у виразі на позиції {start_pos}"))
            tokens.append(('ID', 'str', start_pos))
            continue

        if ch == '0' and i + 1 < n and expr[i+1] in 'xXbB':
            start_pos = i
            prefix = expr[i:i+2]
            i += 2
            val = prefix
            while i < n and (expr[i].isalnum() or expr[i] == '_'):
                val += expr[i]
                i += 1

            digits = val[2:]
            is_hex = prefix.lower() == '0x'
            valid = all(c in '0123456789abcdefABCDEF' for c in digits) if is_hex else all(c in '01' for c in digits)
            if not digits or not valid:
                kind = "шістнадцяткової" if is_hex else "двійкової"
                errors.append((start_pos, f"Некоректний формат {kind} константи '{val}' на позиції {start_pos}"))
            tokens.append(('NUM', val, start_pos))
            continue

        if ch.isdigit() or (ch == '.' and i + 1 < n and expr[i+1].isdigit()):
            start_pos = i
            val = ""
            dots = 0
            has_letters = False

            while i < n and (expr[i].isalnum() or expr[i] in '._'):
                if expr[i] == '.':
                    dots += 1
                    if dots > 1:
                        errors.append((i, f"Зайва десяткова крапка в дробовому числі на позиції {i}"))
                elif expr[i].isalpha() or expr[i] == '_':
                    has_letters = True
                val += expr[i]
                i += 1

            if has_letters:
                if val.endswith(('b', 'B')) and all(c in '01' for c in val[:-1]):
                    tokens.append(('NUM', val, start_pos))
                elif val.endswith(('h', 'H')) and all(c in '0123456789abcdefABCDEF' for c in val[:-1]):
                    tokens.append(('NUM', val, start_pos))
                else:
                    errors.append((start_pos, f"Некоректний ідентифікатор '{val}' на позиції {start_pos}"))
                    tokens.append(('ID', val, start_pos))
            else:
                tokens.append(('NUM', val, start_pos))
            continue

        if ch.isalpha() or ch == '_':
            start_pos = i
            val = ""
            while i < n and (expr[i].isalnum() or expr[i] == '_'):
                val += expr[i]
                i += 1
            tokens.append(('ID', val, start_pos))
            continue

        # Будь-які невідомі символи ($ , # , ? , !...)
        errors.append((i, f"Невідомий символ або некоректний оператор '{ch}' на позиції {i}"))
        i += 1


    state = STATE_OPERAND
    stack = []
    prev_tok = None

    for idx, tok in enumerate(tokens):
        t_type, t_val, t_pos = tok
        next_tok = tokens[idx + 1] if idx + 1 < len(tokens) else None

        if state == STATE_OPERAND:
            if t_type in ('NUM', 'ID'):
                if t_type == 'NUM' and next_tok and next_tok[1] in '([':
                    errors.append((t_pos, f"Некоректний ідентифікатор функції '{t_val}' на позиції {t_pos}"))
                if t_type == 'ID' and next_tok and next_tok[1] in '([':
                    pass
                else:
                    state = STATE_OPERATOR

            elif t_type == 'OP' and t_val in ('+', '-'):
                if prev_tok and prev_tok[0] == 'OP':
                    errors.append((t_pos, f"Неочікуваний оператор '{t_val}' після оператора '{prev_tok[1]}' на позиції {t_pos}"))

            elif t_type == 'OP':
                if prev_tok and prev_tok[0] == 'OP':
                    errors.append((t_pos, f"Неочікуваний оператор '{t_val}' після оператора '{prev_tok[1]}' на позиції {t_pos}"))
                else:
                    errors.append((t_pos, f"Некоректний початок виразу: неочікуваний оператор '{t_val}' на позиції {t_pos}"))

            elif t_type == 'BRACKET' and t_val in '([':
                is_func = bool(prev_tok and prev_tok[0] in ('ID', 'NUM'))
                stack.append((t_val, t_pos, is_func))

            elif t_type == 'BRACKET' and t_val in ')]':
                if not stack:
                    errors.append((t_pos, f"Закриваюча дужка '{t_val}' не має парної відкриваючої на позиції {t_pos}"))
                else:
                    open_ch, open_pos, is_func = stack.pop()

                    if (open_ch == '(' and t_val != ')') or (open_ch == '[' and t_val != ']'):
                        errors.append((t_pos, f"Невідповідність дужок: відкрита '{open_ch}', закрита '{t_val}' на позиції {t_pos}"))

                    if prev_tok and prev_tok[1] in '([':
                        if not is_func:
                            errors.append((t_pos, f"Порожні дужки '()' на позиції {t_pos}"))
                    elif prev_tok and prev_tok[0] == 'COMMA':
                        errors.append((t_pos, f"Пропущено аргумент функції, знайдено '{t_val}' на позиції {t_pos}"))
                    elif prev_tok and prev_tok[0] == 'OP':
                        errors.append((t_pos, f"Неочікуваний токен '{t_val}' після оператора '{prev_tok[1]}' на позиції {t_pos}"))

                state = STATE_OPERATOR

            elif t_type == 'COMMA':
                prev_name = prev_tok[1] if prev_tok else "початку"
                errors.append((t_pos, f"Неочікуваний токен ',' після '{prev_name}' на позиції {t_pos}"))

        elif state == STATE_OPERATOR:
            if t_type == 'OP':
                state = STATE_OPERAND

            elif t_type == 'BRACKET' and t_val in ')]':
                if not stack:
                    errors.append((t_pos, f"Закриваюча дужка '{t_val}' не має парної відкриваючої на позиції {t_pos}"))
                else:
                    open_ch, open_pos, _ = stack.pop()
                    if (open_ch == '(' and t_val != ')') or (open_ch == '[' and t_val != ']'):
                        errors.append((t_pos, f"Невідповідність дужок: відкрита '{open_ch}', закрита '{t_val}' на позиції {t_pos}"))

            elif t_type == 'COMMA':
                in_func = any(is_fn for _, _, is_fn in stack)
                if not in_func:
                    errors.append((t_pos, f"Кома поза списком аргументів функції на позиції {t_pos}"))
                state = STATE_OPERAND

            elif t_type in ('NUM', 'ID') or (t_type == 'BRACKET' and t_val in '(['):
                errors.append((t_pos, f"Пропущено арифметичний оператор перед '{t_val}' на позиції {t_pos}"))
                if t_val in '([':
                    stack.append((t_val, t_pos, False))
                    state = STATE_OPERAND

        prev_tok = tok

    if state == STATE_OPERAND:
        last_name = prev_tok[1] if prev_tok else "початку"
        errors.append((n, f"Неочікуваний кінець виразу після оператора/токена '{last_name}' на позиції {n}"))

    while stack:
        open_ch, open_pos, _ = stack.pop()
        errors.append((open_pos, f"Відкриваюча дужка '{open_ch}' не має парної закриваючої на позиції {open_pos}"))

    return errors

def print_report(expr, title=""):
    if title:
        print(f"ТЕСТ: {title}")

    errors = analyze_expression(expr)
    errors.sort(key=lambda x: x[0])

    n = len(expr)
    pos_line = "".join(str(i % 10) for i in range(n))

    point_chars = [" "] * max(n + 1, 1)
    for pos, _ in errors:
        p = min(pos, len(point_chars) - 1)
        point_chars[p] = "^"
    point_line = "".join(point_chars)

    print(f"[pos]   {pos_line}")
    print(f"[expr]  {expr}")
    print(f"[point] {point_line}")
    print()

    if not errors:
        print("  --> Вираз коректний! Помилок не виявлено.\n")
    else:
        print(f"  --> Виявлено помилок: {len(errors)}")
        for idx, (pos, msg) in enumerate(errors, 1):
            print(f"\t{msg}")
        print()


DEMO_TEST = (
    "Контрольний приклад з опису завдання",
    "-a ++ b - 2v*func((t+2 -, sin(x/*2.01.2), )/8(-)**"
)

SINGLE_TESTS = [
    ("1. Початок і завершення виразу", "*a + nb -"),
    ("2. Множинні оператори підряд", "a ++ nb /* k -+/ g"),
    ("3. Невідомі оператори та символи", "a^b$c - d#h + q%t + !b&(z|t)"),
    ("4. Неправильний формат змінних", "x + var1 + var_2 + _var_3 + var#4 + var!5 + 6var_ + $7 + ?8"),
    ("5. Неправильний формат констант", "125 + 2nb - 0xAB * 0x0R + 0b010 * 0b20 + ABh * 0Rh + 010b*20b"),
    ("6. Помилки у форматі дробів", "0.71/0.72.3 + .3 + 127.0.0.1*8. + 6.07ab - 9f.89hgt"),
    ("7. Помилки з дужками", ")a+b( -(g+h)(g-k))*()) + (-b(t-2*x*(5) + A[7][2-x]"),
    ("8. Помилки з викликом функцій", "2(t) - f2(t) + g()/h(2, )*func(-t/q, f(4-t), -(x+2)*(y-2))")
]

GENERAL_TESTS = [
    ("Загальний тест 1", "/a*b**c + m)*a*b + a*c - a*smn(j*k/m + m"),
    ("Загальний тест 2", '-cos(-&t))/(*(*f)(127.0.0.1, "/dev/null", (t==0)?4more_errors:b^2) - .5'),
    ("Загальний тест 3", "//(*0)- an*0p(a+b)-1.000.5//6(*f(-b, 1.8-0*(2-6) %1 + (++a)/(6x^2+4x-1) + d/dt*(smn(at+q)/(4cos(at)-ht^2)"),
    ("Загальний тест 4", "-(-5x((int*)exp())/t - 3.14.15k/(2x^2-5x-1)*y - A[N*(i++)+j]"),
    ("Загальний тест 5", "-(-exp(3et/4.0.2, 2i-1)/L + )((void*)*f()) + ((i++) + (++i/(i--))/k//) + 6.000.500.5"),
    ("Загальний тест 6", "**f(*k, -p+1, ))2.1.1 + 1.8q((-5x ++ i)"),
    ("Загальний тест 7", "/.1(2x^2-5x+7)-(-i)+ (j++)/0 - )(*f)(2, 7-x, )/q + send(-(2x+7)/A[j, i], 127.0.0.1 ) + )/"),
    ("Загальний тест 8", "101*1+(t-q)+(t+q)//dt - (int)*f(8*t, -(k/h)+A[i+6.], exp() )+t-k*8.001/.0")
]

def main():
    print(" ЛАБОРАТОРНА РОБОТА №1: АНАЛІЗАТОР АРИФМЕТИЧНИХ ВИРАЗІВ (FSM)")
    print("Оберіть режим роботи:")
    print("  1 - Контрольний демо-приклад з методички (за замовчуванням)")
    print("  2 - Одиночні тести (1-8: окремі класи помилок)")
    print("  3 - Загальні тести (1-8: складні комплексні вирази)")
    print("  4 - Запустити ВСІ тести підряд")
    print("  5 - Ввести свій вираз вручну")

    choice = input("\nВаш вибір: ").strip()

    if choice == '2':
        print("\n" + "#" * 75)
        print(" ОДИНОЧНІ ТЕСТИ (1 - 8)")
        print("#" * 75 + "\n")
        for title, expr in SINGLE_TESTS:
            print_report(expr, title)

    elif choice == '3':
        print("\n" + "#" * 75)
        print(" ЗАГАЛЬНІ ТЕСТИ (1 - 8)")
        print("#" * 75 + "\n")
        for title, expr in GENERAL_TESTS:
            print_report(expr, title)

    elif choice == '4':
        print_report(DEMO_TEST[1], DEMO_TEST[0])
        for title, expr in SINGLE_TESTS:
            print_report(expr, title)
        for title, expr in GENERAL_TESTS:
            print_report(expr, title)

    elif choice == '5':
        user_expr = input("\nВведіть вираз:\n> ")
        print()
        print_report(user_expr, "Власний вираз")

    else:
        print_report(DEMO_TEST[1], DEMO_TEST[0])

if __name__ == "__main__":
    main()