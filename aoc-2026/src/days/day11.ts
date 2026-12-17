import { readInputLines } from "../utils/input";

const TOKENS_RE =
    /[a-z]+|-?[0-9]+|[+-<>=]/gm

const symbols = new Map([["+", "ADD"], ["-", "MINUS"], ["<", "LT"], [">", "GT"]])

class Token {
    public readonly str: string;
    public readonly kind: string
    public readonly value: number | null = null;

    constructor(tkn: string) {
        this.str = tkn
        if (/-?[0-9]+/.test(tkn)) {
            this.kind = "INT"
            this.value = Number(tkn)
        } else if (symbols.has(tkn)) {
            this.kind = symbols.get(tkn)!
        } else {
            if (tkn === "if") {
                this.kind = "IF"
            } else {
                this.kind = "ID"
            }
        }
    }
}

class Scanner {
    private source: string;
    private tokens: RegExpExecArray[];
    public current: Token | null;
    
    constructor(source: string) {
        this.source = source;
        this.tokens = this.source.matchAll(TOKENS_RE).toArray()
        this.current = null;
        this.advance()
    }
    
    private nextToken(): Token | null {
        const tkn = this.tokens.shift();
        if (!tkn) {
            return null
        }
        return new Token(tkn[0])
    }
    
    public hasMore() {
        return this.tokens.length > 0
    }
    
    public advance() {
        if (this.hasMore()) {
            this.current = this.nextToken()
        }
    }
    
    public match() {
        const val = this.current!.value;
        this.advance()
        return val
    }
}

abstract class PtNode {
    public readonly name: string;
    public readonly children: (PtNode | Token)[];

    constructor(name: string, children: (PtNode | Token)[]) {
        this.name = name;
        this.children = children
    }
    
    abstract accept(visitor: Visitor): unknown
}


class AssignStmt extends PtNode {
    declare public children: [Token, ArithmeticExpression | ConditionalExpression];
    override accept(visitor: Visitor): void {
        return visitor.visitAssignStmt(this)
    }
}

class ArithmeticExpression extends PtNode {
    declare public children: [Token, Token, Token];
    override accept(visitor: Visitor): number {
        return visitor.visitArithmeticExpression(this)
    }
}

class BooleanExpression extends PtNode {
    declare public children: [Token, Token, Token];
    override accept(visitor: Visitor): boolean {
        return visitor.visitBooleanExpression(this)
    }
}

class ConditionalExpression extends PtNode {
    declare public children: [ArithmeticExpression, BooleanExpression];
    override accept(visitor: Visitor): boolean {
        return visitor.visitConditionalExpression(this);
    }
}

interface Visitor {
    visitAssignStmt(stmt: AssignStmt): void
    visitArithmeticExpression(expr: ArithmeticExpression): number;
    visitBooleanExpression(expr: BooleanExpression): boolean;
    visitConditionalExpression(expr: ConditionalExpression): boolean;
}

class Parser {
    private current: number;
    private tokens: Token[];

    constructor(tokens: Token[]) {
        this.current = 0
        this.tokens = tokens;
    }
    
    public parse(): AssignStmt {
        return this.parseAssignStatement();
    }
    
    private parseAssignStatement(): AssignStmt {
        const destination = this.consume() // ID
        this.consume() // =
        const expr = this.parseExpression()
        return new AssignStmt("assign", [destination, expr])
    }
    
    private parseExpression(): ArithmeticExpression | ConditionalExpression {
        const arith = this.parseArithmeticExpression();
        if (this.current < this.tokens.length && this.tokens[this.current]?.kind === "IF") {
            this.consume() // IF
            const cond = this.parseBooleanExpression()
            return new ConditionalExpression("cond", [arith, cond])
        }
        return arith
    }
    
    private parseArithmeticExpression(): ArithmeticExpression {
        const lhs = this.consume()
        const op = this.consume()
        const rhs = this.consume()
        return new ArithmeticExpression("arith", [lhs, op, rhs])
    }
    
    private parseConditionalExpression(): ConditionalExpression {
        this.consume() // "IF"
        const body = this.parseBooleanExpression();
        return new ConditionalExpression("cond", [body])
    }
    
    private parseBooleanExpression(): BooleanExpression {
        const lhs = this.consume()
        const op = this.consume()
        const rhs = this.consume()
        return new BooleanExpression("boolexpr", [lhs, op, rhs])
    }
    
    private consume(): Token {
        this.current += 1;
        return this.tokens[this.current - 1]
    }
}

class Interpreter implements Visitor {
    private variables: Map<string, number> = new Map();
    
    reset() {
        this.variables.clear()
    }
    
    getVariable(name: string): number {
        return this.variables.get(name)!
    }
    
    setVariable(name: string, value: number) {
        this.variables.set(name, value)
    }

    visitAssignStmt(stmt: AssignStmt): void {
        const [destName, expr] = stmt.children
        if (expr instanceof ArithmeticExpression) {
            const value = expr.accept(this);
            this.variables.set(destName.str, value)
        } else {
            const shouldEval = expr.accept(this)
            if (shouldEval) {
                const value = expr.children[0].accept(this)
                this.variables.set(destName.str, value)
            }
        }
    }
    visitArithmeticExpression(expr: ArithmeticExpression): number {
        const [lhs, operator, rhs] = expr.children
        const left = lhs.kind === "ID" ? this.variables.get(lhs.str)! : lhs.value!
        const right = rhs.kind === "ID" ? this.variables.get(rhs.str)! : rhs.value!
        switch (operator.str) {
            case "+": return left + right
            case "-": return left - right
            default: throw new Error("Invalid arithmetic operator " + operator.str)
        }
    }
    visitBooleanExpression(expr: BooleanExpression): boolean {
        const [lhs, operator, rhs] = expr.children
        const left = lhs.kind === "ID" ? this.variables.get(lhs.str)! : lhs.value!
        const right = rhs.kind === "ID" ? this.variables.get(rhs.str)! : rhs.value!
        switch (operator.str) {
            case "<": return left < right
            case ">": return left > right
            default: throw new Error("Invalid boolean operator " + operator.str)
        }
    }
    visitConditionalExpression(expr: ConditionalExpression): boolean {
        const [_, cond] = expr.children;
        return cond.accept(this)
    }
}

const evaluate = (lines: string[], initialValue: number): number => {
    const interpreter = new Interpreter();
    interpreter.setVariable("acc", initialValue)
    for (const line of lines) {
        const scanner = new Scanner(line);
        const tokens: Token[] = []
        while (scanner.hasMore()) {
            tokens.push(scanner.current!)
            scanner.advance()
        }
        tokens.push(scanner.current!)
        const parser = new Parser(tokens)
        const ast = parser.parse() 
        ast.accept(interpreter)
    }
    return interpreter.getVariable("acc")
}

export const day11: Solver = async (input?: string) => {
    const inputLines = input?.split("\n") ?? await readInputLines("input/day11.txt")

    const part1 = evaluate(inputLines, 2026)
    let count = 0
    for (let i = 0; i < 100_000; i++) {
        const res = evaluate(inputLines, i)
        if (res === 2026) {
            count++
            console.log(`${i} -> 2026. Count=${count}`)
        }
        const resNegative = evaluate(inputLines, i)
        if (resNegative === 2026) {
            count++
            console.log(`${-i} -> 2026. Count=${count}`)
        }
    }
    console.log("Part 1: got " + part1)
    
    return {
        part1,
        part2: -1
    }
}
