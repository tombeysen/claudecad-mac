"""Static checks for claudecad.lsp: balanced parens, and every called
function is either defined in the file or a known core AutoLISP function
available on AutoCAD for Mac (no vla-/vlax-/vlr-)."""
import re, sys, pathlib

CORE = set("""eq null load minusp command-s 
abs and append apply ascii assoc atof atoi boundp caddr cadddr cadr car cdr close command cond cons defun distance
entdel entget entlast entmake entmod entnext entsel entupd equal fix float foreach getenv getvar handent if itoa lambda
length list listp logand logior max member min not nth open or princ progn quote read read-line regapp reverse rtos
setq setvar ssadd ssget ssname sslength strcase strcat strlen subst substr tblnext tblobjname tblsearch type
vl-catch-all-apply vl-catch-all-error-p vl-catch-all-error-message while wcmatch findfile mapcar
1+ 1- + - * / = /= < > <= >= ~ function exit
""".split())
FORBIDDEN = re.compile(r"^(vla-|vlax-|vlr-)", re.I)

def tokens(src):
    i = 0
    while i < len(src):
        c = src[i]
        if c == ';':
            while i < len(src) and src[i] != '\n': i += 1
        elif c == '"':
            j = i + 1
            while src[j] != '"':
                j += 2 if src[j] == '\\' else 1
            yield ('str', src[i:j+1]); i = j
        elif c in "()'":
            yield (c, c)
        elif not c.isspace():
            j = i
            while j < len(src) and not src[j].isspace() and src[j] not in "()\";":
                j += 1
            yield ('sym', src[i:j]); i = j - 1
        i += 1

def parse(toks):
    stack = [[]]
    quote_next = False
    for kind, val in toks:
        if kind == '(':
            stack.append([])
        elif kind == ')':
            lst = stack.pop()
            stack[-1].append(lst)
        elif kind == "'":
            stack[-1].append("'")
        else:
            stack[-1].append(val if kind == 'sym' else ('S', val))
    assert len(stack) == 1, "unbalanced parentheses"
    return stack[0]

def walk(form, defined, calls, quoted=False):
    if not isinstance(form, list):
        return
    items = form
    prev_quote = False
    if items and isinstance(items[0], str) and not quoted and items[0] != "'":
        calls.add(items[0].lower())
    head = items[0].lower() if items and isinstance(items[0], str) else None
    for idx, it in enumerate(items):
        if it == "'":
            prev_quote = True
            continue
        if isinstance(it, list):
            if prev_quote:
                # quoted lambda bodies are code
                if it and it[0] == 'lambda':
                    walk(it, defined, calls)
                    for sub in it[2:]: walk(sub, defined, calls)
            elif head in ('defun', 'lambda') and idx == (2 if head == 'defun' else 1):
                pass  # argument list
            elif head == 'cond':
                for sub in it: walk(sub, defined, calls)
                if it and isinstance(it[0], list): pass
            else:
                walk(it, defined, calls)
        prev_quote = False

def main(path):
    src = pathlib.Path(path).read_text()
    forms = parse(tokens(src))
    defined = set()
    for f in forms:
        if isinstance(f, list) and f and f[0] == 'defun':
            defined.add(f[1].lower())
    # nested defuns (*error*)
    defined |= {m.lower() for m in re.findall(r"\(defun\s+([^\s(]+)", src)}
    calls = set()
    for f in forms: walk(f, defined, calls)
    bad = sorted(c for c in calls if FORBIDDEN.match(c))
    unknown = sorted(c for c in calls if c not in CORE and c not in defined
                     and not c.startswith('S') and c != "'" )
    print(f"{len(forms)} top-level forms, {len(defined)} functions defined")
    if bad: print("FORBIDDEN on Mac:", bad)
    if unknown: print("Unknown functions:", unknown)
    sys.exit(1 if bad or unknown else 0)

if __name__ == '__main__':
    main(sys.argv[1] if len(sys.argv) > 1 else 'lisp/claudecad.lsp')
