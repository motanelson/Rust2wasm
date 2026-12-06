
using System;
using System.IO;
using System.Text;
using System.Collections.Generic;
using System.Diagnostics;
using System.Linq;

// Rust subset to WebAssembly compiler
// Usage: rust2wasm.exe input.rs output.wasm

class Token
{
    public string Type = "";
    public string Value = "";
    public int Line;
    public int Col;
}

class Expr
{
    public string Kind = "";
    public string Op = "";
    public string Name = "";
    public int Value;
    public int Line;
    public List<Expr> Args = new List<Expr>();
    public Expr Left, Right, Operand;
}

class Stmt
{
    public string Kind = "";
    public string Name = "";
    public Expr Expr;
    public Expr Cond;
    public List<Stmt> Body = new List<Stmt>();
    public List<Stmt> ElseBody;
    public bool Semi;
}

class Parameter
{
    public string Name;
}

class Function
{
    public string Name;
    public bool IsPublic;
    public bool IsExternal;
    public bool HasReturn;
    public List<Parameter> Params = new List<Parameter>();
    public List<Stmt> Body = new List<Stmt>();
}

class Compiler
{
    List<Token> tokens = new List<Token>();
    int pos;

    List<Function> imports = new List<Function>();
    List<Function> functions = new List<Function>();

    Dictionary<string, int> functionIndexes =
        new Dictionary<string, int>();

    Dictionary<string, Function> signatures =
        new Dictionary<string, Function>();

    List<(int parameters, bool result)> types =
        new List<(int, bool)>();

    Dictionary<string, int> typeIndexes =
        new Dictionary<string, int>();

    List<byte> watBytes = new List<byte>();

    static void ULEB(List<byte> b, uint value)
    {
        do
        {
            byte x = (byte)(value & 127);
            value >>= 7;
            if (value != 0) x |= 128;
            b.Add(x);
        }
        while (value != 0);
    }

    static void SLEB(List<byte> b, int value)
    {
        bool more = true;

        while (more)
        {
            byte x = (byte)(value & 127);
            value >>= 7;

            if ((value == 0 && (x & 64) == 0) ||
                (value == -1 && (x & 64) != 0))
                more = false;
            else
                x |= 128;

            b.Add(x);
        }
    }

    static void WriteString(List<byte> b, string s)
    {
        byte[] data = Encoding.UTF8.GetBytes(s);
        ULEB(b, (uint)data.Length);
        b.AddRange(data);
    }

    static List<byte> Section(byte id, List<byte> data)
    {
        List<byte> result = new List<byte>();
        result.Add(id);
        ULEB(result, (uint)data.Count);
        result.AddRange(data);
        return result;
    }

    int TypeIndex(Function f)
    {
        string key = f.Params.Count + ":" + f.HasReturn;

        if (typeIndexes.ContainsKey(key))
            return typeIndexes[key];

        int index = types.Count;

        types.Add((f.Params.Count, f.HasReturn));
        typeIndexes[key] = index;

        return index;
    }

    // --------------------------------------------------
    // TOKENIZER
    // --------------------------------------------------

    void Tokenize(string source)
    {
        tokens.Clear();

        int i = 0;
        int line = 1;
        int col = 1;

        while (i < source.Length)
        {
            char c = source[i];

            if (c == '\n')
            {
                line++;
                col = 1;
                i++;
                continue;
            }

            if (char.IsWhiteSpace(c))
            {
                col++;
                i++;
                continue;
            }

            if (c == '/' && i + 1 < source.Length)
            {
                if (source[i + 1] == '/')
                {
                    while (i < source.Length &&
                           source[i] != '\n')
                    {
                        i++;
                        col++;
                    }
                    continue;
                }

                if (source[i + 1] == '*')
                {
                    i += 2;
                    col += 2;

                    while (i + 1 < source.Length &&
                           !(source[i] == '*' &&
                             source[i + 1] == '/'))
                    {
                        if (source[i] == '\n')
                        {
                            line++;
                            col = 1;
                        }
                        else col++;

                        i++;
                    }

                    if (i + 1 >= source.Length)
                        throw new Exception("Unclosed comment.");

                    i += 2;
                    col += 2;
                    continue;
                }
            }

            if (c == '"')
            {
                int start = i;
                int startCol = col;

                i++;
                col++;

                while (i < source.Length && source[i] != '"')
                {
                    if (source[i] == '\\' && i + 1 < source.Length)
                        i++;

                    i++;
                    col++;
                }

                if (i >= source.Length)
                    throw new Exception("Unclosed string.");

                i++;
                col++;

                tokens.Add(new Token
                {
                    Type = "STRING",
                    Value = source.Substring(start + 1,
                        i - start - 2),
                    Line = line,
                    Col = startCol
                });

                continue;
            }

            if (char.IsDigit(c))
            {
                int start = i;

                while (i < source.Length &&
                       char.IsDigit(source[i]))
                {
                    i++;
                    col++;
                }

                tokens.Add(new Token
                {
                    Type = "NUM",
                    Value = source.Substring(start, i - start),
                    Line = line,
                    Col = col
                });

                continue;
            }

            if (char.IsLetter(c) || c == '_')
            {
                int start = i;

                while (i < source.Length &&
                       (char.IsLetterOrDigit(source[i]) ||
                        source[i] == '_'))
                {
                    i++;
                    col++;
                }

                string value = source.Substring(start, i - start);

                tokens.Add(new Token
                {
                    Type = "ID",
                    Value = value,
                    Line = line,
                    Col = col
                });

                continue;
            }

            string two = i + 1 < source.Length
                ? source.Substring(i, 2)
                : "";

            string[] operators =
            {
                "->", "==", "!=", "<=", ">=",
                "<<", ">>", "&&", "||",
                "+=", "-=", "*="
            };

            if (operators.Contains(two))
            {
                tokens.Add(new Token
                {
                    Type = "OP",
                    Value = two,
                    Line = line,
                    Col = col
                });

                i += 2;
                col += 2;
                continue;
            }

            if ("+-*/%<>=!&|^(){}[];:,".Contains(c))
            {
                tokens.Add(new Token
                {
                    Type = "OP",
                    Value = c.ToString(),
                    Line = line,
                    Col = col
                });

                i++;
                col++;
                continue;
            }

            throw new Exception(
                "Unexpected character '" + c +
                "' at line " + line);
        }

        tokens.Add(new Token
        {
            Type = "EOF",
            Value = "",
            Line = line,
            Col = col
        });

        pos = 0;
    }

    Token Peek(int offset = 0)
    {
        return tokens[Math.Min(pos + offset, tokens.Count - 1)];
    }

    Token Next()
    {
        return tokens[pos++];
    }

    bool Match(string value)
    {
        if (Peek().Value == value)
        {
            Next();
            return true;
        }

        return false;
    }

    Token Expect(string value)
    {
        Token t = Next();

        if (t.Value != value)
            throw new Exception(
                "Expected '" + value +
                "' at line " + t.Line +
                ", got '" + t.Value + "'.");

        return t;
    }

    Token ExpectID()
    {
        Token t = Next();

        if (t.Type != "ID")
            throw new Exception(
                "Expected identifier at line " + t.Line);

        return t;
    }

    // --------------------------------------------------
    // PARSER
    // --------------------------------------------------

    Function ParseSignature(bool external)
    {
        Expect("fn");

        Function f = new Function();
        f.Name = ExpectID().Value;
        f.IsExternal = external;

        Expect("(");

        while (Peek().Value != ")")
        {
            Parameter p = new Parameter();
            p.Name = ExpectID().Value;

            Expect(":");
            Expect("i32");

            f.Params.Add(p);

            if (!Match(","))
                break;
        }

        Expect(")");

        if (Match("->"))
        {
            Expect("i32");
            f.HasReturn = true;
        }

        return f;
    }

    List<Stmt> ParseBlock()
    {
        Expect("{");

        List<Stmt> result = new List<Stmt>();

        while (Peek().Value != "}")
        {
            if (Peek().Type == "EOF")
                throw new Exception("Unclosed block.");

            result.Add(ParseStatement());
        }

        Expect("}");

        return result;
    }

    Stmt ParseStatement()
    {
        if (Match("let"))
        {
            Match("mut");

            string name = ExpectID().Value;

            if (Match(":"))
                Expect("i32");

            Expect("=");

            Expr e = ParseExpression();

            Expect(";");

            return new Stmt
            {
                Kind = "let",
                Name = name,
                Expr = e
            };
        }

        if (Match("return"))
        {
            Expr e = null;

            if (Peek().Value != ";")
                e = ParseExpression();

            Expect(";");

            return new Stmt
            {
                Kind = "return",
                Expr = e
            };
        }

        if (Match("if"))
        {
            Expr condition = ParseExpression();

            List<Stmt> body = ParseBlock();
            List<Stmt> elseBody = null;

            if (Match("else"))
            {
                if (Peek().Value == "if")
                    elseBody = new List<Stmt> { ParseStatement() };
                else
                    elseBody = ParseBlock();
            }

            return new Stmt
            {
                Kind = "if",
                Cond = condition,
                Body = body,
                ElseBody = elseBody
            };
        }

        if (Match("while"))
        {
            Expr condition = ParseExpression();

            return new Stmt
            {
                Kind = "while",
                Cond = condition,
                Body = ParseBlock()
            };
        }

        if (Peek().Type == "ID" &&
            new[] { "=", "+=", "-=", "*=" }
                .Contains(Peek(1).Value))
        {
            string name = Next().Value;
            string op = Next().Value;

            Expr e = ParseExpression();

            if (op != "=")
            {
                e = new Expr
                {
                    Kind = "binary",
                    Op = op.Substring(0, 1),
                    Left = new Expr
                    {
                        Kind = "var",
                        Name = name
                    },
                    Right = e
                };
            }

            Expect(";");

            return new Stmt
            {
                Kind = "assign",
                Name = name,
                Expr = e
            };
        }

        Expr expression = ParseExpression();
        bool semi = Match(";");

        return new Stmt
        {
            Kind = "expr",
            Expr = expression,
            Semi = semi
        };
    }

    Expr Node(string op, Expr left, Expr right)
    {
        return new Expr
        {
            Kind = "binary",
            Op = op,
            Left = left,
            Right = right
        };
    }

    Expr ParseExpression()
    {
        return ParseBinary(0);
    }

    int Precedence(string op)
    {
        switch (op)
        {
            case "||": return 1;
            case "&&": return 2;
            case "|": return 3;
            case "^": return 4;
            case "&": return 5;
            case "==":
            case "!=": return 6;
            case "<":
            case ">":
            case "<=":
            case ">=": return 7;
            case "<<":
            case ">>": return 8;
            case "+":
            case "-": return 9;
            case "*":
            case "/":
            case "%": return 10;
        }

        return -1;
    }

    Expr ParseBinary(int min)
    {
        Expr left = ParseUnary();

        while (true)
        {
            string op = Peek().Value;
            int p = Precedence(op);

            if (p < min)
                break;

            Next();

            Expr right = ParseBinary(p + 1);
            left = Node(op, left, right);
        }

        return left;
    }

    Expr ParseUnary()
    {
        if (Match("-"))
        {
            return Node("-",
                new Expr { Kind = "num", Value = 0 },
                ParseUnary());
        }

        if (Match("!"))
        {
            return new Expr
            {
                Kind = "unary",
                Op = "!",
                Operand = ParseUnary()
            };
        }

        return ParsePrimary();
    }

    Expr ParsePrimary()
    {
        Token t = Next();

        if (t.Type == "NUM")
        {
            return new Expr
            {
                Kind = "num",
                Value = int.Parse(t.Value)
            };
        }

        if (t.Value == "(")
        {
            Expr e = ParseExpression();
            Expect(")");
            return e;
        }

        if (t.Type == "ID")
        {
            Expr e = new Expr
            {
                Kind = "var",
                Name = t.Value
            };

            if (Match("("))
            {
                e.Kind = "call";

                while (Peek().Value != ")")
                {
                    e.Args.Add(ParseExpression());

                    if (!Match(","))
                        break;
                }

                Expect(")");
            }

            return e;
        }

        throw new Exception(
            "Unexpected token '" + t.Value +
            "' at line " + t.Line);
    }

    void ParseProgram()
    {
        while (Peek().Type != "EOF")
        {
            bool external = false;
            bool isPublic = false;

            if (Match("extern"))
            {
                external = true;

                if (Peek().Type == "STRING")
                    Next();

                Expect("{");

                while (Peek().Value != "}")
                {
                    Function f = ParseSignature(true);
                    Expect(";");

                    imports.Add(f);
                }

                Expect("}");
                continue;
            }

            if (Match("pub"))
                isPublic = true;

            Function fn = ParseSignature(false);
            fn.IsPublic = isPublic;
            fn.Body = ParseBlock();

            functions.Add(fn);
        }
    }

    // --------------------------------------------------
    // CONSTANT FOLDING
    // --------------------------------------------------

    int? Fold(Expr e)
    {
        if (e == null)
            return null;

        if (e.Kind == "num")
            return e.Value;

        if (e.Kind == "unary")
        {
            int? v = Fold(e.Operand);

            if (v.HasValue && e.Op == "!")
                return v.Value == 0 ? 1 : 0;

            return null;
        }

        if (e.Kind != "binary")
            return null;

        int? a = Fold(e.Left);
        int? b = Fold(e.Right);

        if (!a.HasValue || !b.HasValue)
            return null;

        unchecked
        {
            switch (e.Op)
            {
                case "+": return a.Value + b.Value;
                case "-": return a.Value - b.Value;
                case "*": return a.Value * b.Value;
                case "/":
                    if (b.Value != 0 &&
                        !(a.Value == int.MinValue && b.Value == -1))
                        return a.Value / b.Value;
                    break;
                case "%":
                    if (b.Value != 0 &&
                        !(a.Value == int.MinValue && b.Value == -1))
                        return a.Value % b.Value;
                    break;
                case "&": return a.Value & b.Value;
                case "|": return a.Value | b.Value;
                case "^": return a.Value ^ b.Value;
                case "<<": return a.Value << b.Value;
                case ">>": return a.Value >> b.Value;
                case "==": return a.Value == b.Value ? 1 : 0;
                case "!=": return a.Value != b.Value ? 1 : 0;
                case "<": return a.Value < b.Value ? 1 : 0;
                case ">": return a.Value > b.Value ? 1 : 0;
                case "<=": return a.Value <= b.Value ? 1 : 0;
                case ">=": return a.Value >= b.Value ? 1 : 0;
                case "&&":
                    return a.Value != 0 && b.Value != 0 ? 1 : 0;
                case "||":
                    return a.Value != 0 || b.Value != 0 ? 1 : 0;
            }
        }

        return null;
    }

    void Optimize(Expr e)
    {
        if (e == null)
            return;

        Optimize(e.Left);
        Optimize(e.Right);
        Optimize(e.Operand);

        foreach (Expr a in e.Args)
            Optimize(a);

        int? result = Fold(e);

        if (result.HasValue)
        {
            e.Kind = "num";
            e.Value = result.Value;
            e.Left = null;
            e.Right = null;
            e.Operand = null;
            e.Args.Clear();
        }
    }

    void OptimizeBlock(List<Stmt> body)
    {
        foreach (Stmt s in body)
        {
            Optimize(s.Expr);
            Optimize(s.Cond);

            OptimizeBlock(s.Body);

            if (s.ElseBody != null)
                OptimizeBlock(s.ElseBody);
        }
    }

    // --------------------------------------------------
    // WASM CODE GENERATION
    // --------------------------------------------------

    Dictionary<string, int> locals;
    List<byte> code;
    int declaredLocals;
    Function current;

    void EnsureLocal(string name)
    {
        if (locals.ContainsKey(name))
            return;

        locals[name] = locals.Count;
        declaredLocals++;
    }

    void ScanLocals(List<Stmt> body)
    {
        foreach (Stmt s in body)
        {
            if (s.Kind == "let")
                EnsureLocal(s.Name);

            ScanLocals(s.Body);

            if (s.ElseBody != null)
                ScanLocals(s.ElseBody);
        }
    }

    void EmitExpr(Expr e)
    {
        if (e == null)
            return;

        if (e.Kind == "num")
        {
            code.Add(0x41);
            SLEB(code, e.Value);
            return;
        }

        if (e.Kind == "var")
        {
            if (!locals.ContainsKey(e.Name))
                throw new Exception("Undefined variable: " + e.Name);

            code.Add(0x20);
            ULEB(code, (uint)locals[e.Name]);
            return;
        }

        if (e.Kind == "unary")
        {
            EmitExpr(e.Operand);

            code.Add(0x45);
            return;
        }

        if (e.Kind == "binary")
        {
            EmitExpr(e.Left);
            EmitExpr(e.Right);

            byte op;

            switch (e.Op)
            {
                case "+": op = 0x6a; break;
                case "-": op = 0x6b; break;
                case "*": op = 0x6c; break;
                case "/": op = 0x6d; break;
                case "%": op = 0x6f; break;
                case "&": op = 0x71; break;
                case "|": op = 0x72; break;
                case "^": op = 0x73; break;
                case "<<": op = 0x74; break;
                case ">>": op = 0x75; break;
                case "==": op = 0x46; break;
                case "!=": op = 0x47; break;
                case "<": op = 0x48; break;
                case ">": op = 0x4a; break;
                case "<=": op = 0x4c; break;
                case ">=": op = 0x4e; break;
                case "&&":
                    code.Add(0x47);
                    code.Add(0x47);
                    code.Add(0x71);
                    return;
                case "||":
                    code.Add(0x72);
                    code.Add(0x45);
                    return;
                default:
                    throw new Exception("Unsupported operator: " + e.Op);
            }

            code.Add(op);
            return;
        }

        if (e.Kind == "call")
        {
            if (e.Name == "memory_store")
            {
                if (e.Args.Count != 2)
                    throw new Exception("memory_store requires 2 arguments.");

                EmitExpr(e.Args[0]);
                EmitExpr(e.Args[1]);

                code.Add(0x36);
                code.Add(0x02);
                code.Add(0x00);
                return;
            }

            if (e.Name == "memory_load")
            {
                if (e.Args.Count != 1)
                    throw new Exception("memory_load requires 1 argument.");

                EmitExpr(e.Args[0]);

                code.Add(0x28);
                code.Add(0x02);
                code.Add(0x00);
                return;
            }

            if (!functionIndexes.ContainsKey(e.Name))
                throw new Exception("Undefined function: " + e.Name);

            Function target = signatures[e.Name];

            if (target.Params.Count != e.Args.Count)
                throw new Exception("Incorrect argument count for " + e.Name);

            foreach (Expr arg in e.Args)
                EmitExpr(arg);

            code.Add(0x10);
            ULEB(code, (uint)functionIndexes[e.Name]);
        }
    }

    bool ProducesValue(Expr e)
    {
        if (e.Kind != "call")
            return true;

        if (e.Name == "memory_store")
            return false;

        if (e.Name == "memory_load")
            return true;

        return signatures[e.Name].HasReturn;
    }

    void EmitBlock(List<Stmt> body, bool root)
    {
        for (int i = 0; i < body.Count; i++)
        {
            Stmt s = body[i];

            bool last = root && i == body.Count - 1;

            if (s.Kind == "let" || s.Kind == "assign")
            {
                if (!locals.ContainsKey(s.Name))
                    throw new Exception("Undefined variable: " + s.Name);

                EmitExpr(s.Expr);

                code.Add(0x21);
                ULEB(code, (uint)locals[s.Name]);
            }
            else if (s.Kind == "return")
            {
                if (s.Expr != null)
                    EmitExpr(s.Expr);

                code.Add(0x0f);
            }
            else if (s.Kind == "expr")
            {
                EmitExpr(s.Expr);

                if (last && !s.Semi && current.HasReturn)
                {
                    // Implicit return value remains on the stack.
                }
                else if (ProducesValue(s.Expr))
                {
                    code.Add(0x1a);
                }
            }
            else if (s.Kind == "if")
            {
                EmitExpr(s.Cond);

                code.Add(0x04);
                code.Add(0x40);

                EmitBlock(s.Body, false);

                if (s.ElseBody != null)
                {
                    code.Add(0x05);
                    EmitBlock(s.ElseBody, false);
                }

                code.Add(0x0b);
            }
            else if (s.Kind == "while")
            {
                code.Add(0x02);
                code.Add(0x40);

                code.Add(0x03);
                code.Add(0x40);

                EmitExpr(s.Cond);

                code.Add(0x45);
                code.Add(0x0d);
                code.Add(0x01);

                EmitBlock(s.Body, false);

                code.Add(0x0c);
                code.Add(0x00);

                code.Add(0x0b);
                code.Add(0x0b);
            }
        }

        if (root && current.HasReturn)
        {
            bool hasValue = body.Count > 0 &&
                body[body.Count - 1].Kind == "expr" &&
                !body[body.Count - 1].Semi;

            bool hasReturn = body.Count > 0 &&
                body[body.Count - 1].Kind == "return";

            if (!hasValue && !hasReturn)
            {
                code.Add(0x41);
                code.Add(0x00);
            }
        }
    }

    List<byte> CompileFunction(Function f)
    {
        current = f;

        locals = new Dictionary<string, int>();

        for (int i = 0; i < f.Params.Count; i++)
            locals[f.Params[i].Name] = i;

        declaredLocals = 0;

        ScanLocals(f.Body);

        code = new List<byte>();

        EmitBlock(f.Body, true);

        code.Add(0x0b);

        List<byte> body = new List<byte>();

        if (declaredLocals > 0)
        {
            body.Add(0x01);
            ULEB(body, (uint)declaredLocals);
            body.Add(0x7f);
        }
        else
        {
            body.Add(0x00);
        }

        body.AddRange(code);

        List<byte> result = new List<byte>();

        ULEB(result, (uint)body.Count);
        result.AddRange(body);

        return result;
    }

    // --------------------------------------------------
    // FINAL WEBASSEMBLY MODULE
    // --------------------------------------------------

    public byte[] Compile(string source, bool optimize)
    {
        Tokenize(source);

        ParseProgram();

        if (optimize)
        {
            foreach (Function f in functions)
                OptimizeBlock(f.Body);
        }

        foreach (Function f in imports.Concat(functions))
        {
            if (functionIndexes.ContainsKey(f.Name))
                throw new Exception("Duplicate function: " + f.Name);

            functionIndexes[f.Name] = functionIndexes.Count;
            signatures[f.Name] = f;
            TypeIndex(f);
        }

        List<byte> output = new List<byte>
        {
            0x00, 0x61, 0x73, 0x6d,
            0x01, 0x00, 0x00, 0x00
        };

        // Type section
        List<byte> type = new List<byte>();
        ULEB(type, (uint)types.Count);

        foreach (var t in types)
        {
            type.Add(0x60);

            ULEB(type, (uint)t.parameters);

            for (int i = 0; i < t.parameters; i++)
                type.Add(0x7f);

            ULEB(type, t.result ? 1u : 0u);

            if (t.result)
                type.Add(0x7f);
        }

        output.AddRange(Section(1, type));

        // Import section
        if (imports.Count > 0)
        {
            List<byte> imp = new List<byte>();

            ULEB(imp, (uint)imports.Count);

            foreach (Function f in imports)
            {
                WriteString(imp, "env");
                WriteString(imp, f.Name);

                imp.Add(0x00);

                ULEB(imp, (uint)TypeIndex(f));
            }

            output.AddRange(Section(2, imp));
        }

        // Function section
        List<byte> func = new List<byte>();

        ULEB(func, (uint)functions.Count);

        foreach (Function f in functions)
            ULEB(func, (uint)TypeIndex(f));

        output.AddRange(Section(3, func));

        // Memory section: one 64 KB page
        output.AddRange(Section(5,
            new List<byte> { 0x01, 0x00, 0x01 }));

        // Export section
        List<Function> exported =
            functions.Where(f => f.IsPublic).ToList();

        List<byte> exp = new List<byte>();

        ULEB(exp, (uint)(exported.Count + 1));

        foreach (Function f in exported)
        {
            WriteString(exp, f.Name);
            exp.Add(0x00);

            ULEB(exp, (uint)functionIndexes[f.Name]);
        }

        WriteString(exp, "memory");
        exp.Add(0x02);
        exp.Add(0x00);

        output.AddRange(Section(7, exp));

        // Code section
        List<byte> codeSection = new List<byte>();

        ULEB(codeSection, (uint)functions.Count);

        foreach (Function f in functions)
            codeSection.AddRange(CompileFunction(f));

        output.AddRange(Section(10, codeSection));

        return output.ToArray();
    }
}

class Program
{
    static int Main(string[] args)
    {
        Console.BackgroundColor=ConsoleColor.White;
        Console.ForegroundColor = ConsoleColor.Black;
        Console.Clear();

        if (args.Length != 2)
        {
            Console.WriteLine("Usage:");
            Console.WriteLine("rust2wasm.exe file.rs file.wasm");
            return 1;
        }

        string input = args[0];
        string output = args[1];

        try
        {
            if (!File.Exists(input))
                throw new Exception("Input file not found: " + input);

            Console.WriteLine("Reading: " + input);

            string source = File.ReadAllText(input);

            Stopwatch timer = Stopwatch.StartNew();

            Compiler compiler = new Compiler();

            // Enable constant folding optimization
            byte[] wasm = compiler.Compile(source, true);

            timer.Stop();

            File.WriteAllBytes(output, wasm);

            Console.WriteLine();
            Console.WriteLine("Compilation successful!");
            Console.WriteLine("Input:       " + input);
            Console.WriteLine("Output:      " + output);
            Console.WriteLine("Wasm size:   " + wasm.Length + " bytes");
            Console.WriteLine("Time:        " + timer.ElapsedMilliseconds + " ms");

            Console.WriteLine();
            Console.WriteLine("WebAssembly magic: " +
                BitConverter.ToString(wasm, 0, 8));

            return 0;
        }
        catch (Exception ex)
        {
            Console.WriteLine();
            Console.WriteLine("COMPILATION ERROR:");
            Console.WriteLine(ex.Message);

            return 1;
        }
    }
}
