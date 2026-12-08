import ast
import struct
import sys

out = sys.stdout.buffer


def byte(value):
    out.write(bytes((value,)))


def integer(value):
    out.write(struct.pack(">i", value))


def string(value):
    data = value.encode("utf-16-be", errors="surrogatepass")
    integer(len(data) // 2)
    out.write(data)


def optional_integer(value):
    integer(-1 if value is None else value)


def write_tree(root):
    # Postorder serialization keeps deeply nested expressions off the Python stack.
    pending = [(False, root)]
    while pending:
        emit, value = pending.pop()
        kind = type(value)
        if isinstance(value, ast.AST):
            if not emit:
                pending.append((True, value))
                pending.extend((False, getattr(value, name, None)) for name in reversed(value._fields))
                continue
            byte(1)
            string(kind.__name__)
            integer(len(value._fields))
            for name in value._fields:
                string(name)
            for attribute in ("lineno", "col_offset", "end_lineno", "end_col_offset"):
                optional_integer(getattr(value, attribute, None))
        elif kind is list or kind is tuple:
            if not emit:
                pending.append((True, value))
                pending.extend((False, item) for item in reversed(value))
                continue
            byte(2 if kind is list else 3)
            integer(len(value))
        elif value is None:
            byte(4)
        elif value is Ellipsis:
            byte(5)
        elif kind is bool:
            byte(6 if value else 7)
        elif kind is int:
            byte(8)
            string(format(value, "x"))
        elif kind is float:
            byte(9)
            out.write(struct.pack(">d", value))
        elif kind is complex:
            byte(10)
            out.write(struct.pack(">dd", value.real, value.imag))
        elif kind is bytes:
            byte(11)
            integer(len(value))
            out.write(value)
        elif kind is str:
            byte(12)
            string(value)
        else:
            raise TypeError(f"Unsupported AST value: {kind!r}")
    byte(0)


def main():
    if sys.implementation.name != "cpython" or sys.version_info[:2] != (3, 12):
        byte(2)
        string(f"Expected CPython 3.12, found {sys.implementation.name} {sys.version.split()[0]}")
        return

    mode, filename, type_comments, encoded = sys.argv[1:]
    source_bytes = sys.stdin.buffer.read()
    source = source_bytes if encoded == "true" else source_bytes.decode("utf-8")
    try:
        tree = ast.parse(source, filename=filename, mode=mode, type_comments=type_comments == "true")
    except SyntaxError as error:
        byte(1)
        string(error.msg)
        for position in (error.lineno, error.offset, error.end_lineno, error.end_offset):
            optional_integer(position)
        return
    except (ValueError, RecursionError) as error:
        byte(2)
        string(str(error))
        return
    byte(0)
    write_tree(tree)


main()
