package main

import (
	"bufio" //io
	"fmt" // Prints outputs, prompts, and formatted error messages to the console.
	"math"
	"os"
	"regexp"
	"sort"
	"strconv"
	"strings"
	"unicode"
)

type Token struct {
	Kind string
	Text string
}

type Lexer struct {
	input string //these are 100% user defined identifiers, variable names actually
	pos   int
}

//same as kotlin with map, type, content

// func (optional reciever) name (int parameter,s) (returntype,s) {return 1, return 2} ...... yes multiple returntype*

func (l *Lexer) Tokenize() ([]Token, error) { // l is our reference pointing to *lexer pointer; captializing method name makes it public Tokenize.
//reciever so like we can link funcitons to different structs (NO CLASSES) anywhere in the code
	
//[]Token, error are our return types
//In Go, methods are written outside the struct, so you explicitly pass in the instance at the beginning. You use l.pos where you would normally write this.pos in Java
	
	// so lexer is the class with these attached to it, and we do * so we modify the exact instance of the struct not the copy

	//kt doesnt have pointers so lets get back to this
	
	tokens := []Token{} // := type inference (new concept not in kotlin)
	// if we declare with var we need a datatype
	// if we use inference then we get the default of what it looks like .0 for float, etc, but say we want a float64, or if we dont know the value yet
	// by default var values are 0, "", false

	//so we have a dynamically sized list []token of the class; and its {} empty
	
	for l.pos < len(l.input) { //for position int in our string

		//like kotlin we and go by each non whitespace and assign them
		
		r := rune(l.input[l.pos]) // rune is a built-in type alias for int32; int 32 for multi byte characters, like char but we can handle any utf, in the case that theyre larger than a byte
		//rune of the pos on the string
		
		if unicode.IsSpace(r) { //no parenthesis for conditionals; btw we can declare vars in the codition then ; condition
			l.pos++
			continue
		} //increment first then continue to next token

		
		if (r >= '0' && r <= '9') || r == '.' { //ok if r is a number of decimal point
			
			start := l.pos //define the start (locally)
			dot := false 
			
			for l.pos < len(l.input) { //l.pos didnt change, keep going to l.input
				c := l.input[l.pos] //temp var, destroyed per iteration
				if c >= '0' && c <= '9' {
					l.pos++ //if number then next next next until forloop ends
				} else if c == '.' && !dot {
					dot = true
					l.pos++ //exactly one decimal
				} else {
					break
				}
			} //so we just reach the end
			
			text := l.input[start:l.pos] //slice from start to position, string of multiple runes
			
			if text == "." { //ONLY a decimal??
				return nil, fmt.Errorf("invalid number '.'") //we return nil on pointers on failure, nil for the pointer if something goes wrong
				//error is a plain value dwelling among the code so we can handle it where it happens, its tangible

				//remember our return value is pointer (an array is a pointer), error
			}//so on correct cases, AT LEAST ONE NIL, LEFT (BAD) or RIGHT (GOOD)
			
			if _, err := strconv.ParseFloat(text, 64); err != nil { //underscore is a blank identifier, because our return values are 2
				//declaring a variable you don't use causes a compiler error
				
				//discard the number only look at the error
				//convert the string into float64 (if you somehow cant convert using this predef func)
				//if err is not nil, then there IS an error (non-null error) therefore , return nil value,error
				
				//write-only placeholder that tells the compiler to intentionally ignore a value. we care only about error, not the nil (pointer)
				return nil, fmt.Errorf("invalid number %q", text)
			}
			
			tokens = append(tokens, Token{"NUMBER", text})
			//but if theres no error when converting, send this text to tokens, we have one token
			continue // next char (forloop for whole input again)
		}
		if unicode.IsLetter(r) || r == '_' {
			start := l.pos
			for l.pos < len(l.input) { //while does not exist, only forloops
				c := rune(l.input[l.pos])
				if unicode.IsLetter(c) || unicode.IsDigit(c) || c == '_' {
					l.pos++
				} else {
					break
				}
			}
			tokens = append(tokens, Token{"IDENT", l.input[start:l.pos]})
			continue
		}// no need to error check typesafety because we already know its a string

		//we continued, so this would be a first encounter at the next iteration
		
		kind := map[byte]string{ //declare map
			'+': "PLUS", '-': "MINUS", '*': "STAR", '/': "SLASH",
			'%': "PERCENT", '^': "CARET", '(': "LPAREN",
			')': "RPAREN", ',': "COMMA",
		}[l.input[l.pos]] //Take the character we found in pos [[]]... then match it to the map, save it in kind

//Once this whole line finishes, the map is thrown away, so its redeclared every time

//kind is the only thing we want. its a string holding the value

		if kind == "" {
			return nil, fmt.Errorf("unexpected character %q", l.input[l.pos])
			}//if empty, error, that means expression has no operator
		//but what if single pass no kind, just an x=9, then we have a different code for that, chill, diff setting remember
		
		tokens = append(tokens, Token{kind, l.input[l.pos : l.pos+1]})
		l.pos++
	}//append the operator
	//this is the end of the for loop, no need to continue
	//itll just keep going until and of input

	return append(tokens, Token{"EOF", ""}), nil
} //then finally return the list, appended with an EOF type token with a value of "", then nil for error

//------------

type Expr interface{ isExpr() } //decalre an expression interface like kotlin

type Number struct{ Value float64 } // all numbers are float 64, so basically one attribute, with is expr methods

func (Number) isExpr() {} //these are just prototypes (declare in memory before actual content)
// funct, linked item (NOT POINTER; WE MAKE COPIES EVERY CALL), name {content},  void no return, not even error?

type Variable struct{ Name string }

func (Variable) isExpr() {}

type Unary struct {
	Op    string
	Right Expr
}

func (Unary) isExpr() {}

type Binary struct {
	Left  Expr
	Op    string
	Right Expr
}

func (Binary) isExpr() {}

type Call struct {
	Name string
	Args []Expr
} //this is new, whats a call??
//basically a funciton call

//i assume funcitons, sin(x) type, same as kotlin only one arg though

func (Call) isExpr() {}

type Parser struct {
	tokens []Token
	pos    int
} //list of tokens (already tokenized)

func (p *Parser) current() Token { return p.tokens[p.pos] }
// same parser, doesnt make a new copy, returns the value at position
//thats all there is, gets current pos

func (p *Parser) advance() Token {
	t := p.current() //t holds a COPY of the value (holds token contents)
	p.pos++ //basically i++
	return t
} //next pos, t is equal to the current p (value), incrememnt p
//ok this is updated universally in memory because p is a *parser
//p is a pointer,

//T does not update post increment, t stays as it is, then pos increments, so j.advance() gives us current pval and next pos
//basically a postfix

//t is not universal (doesnt matter, single use only)

func (p *Parser) match(kind string) bool { //kind is defined here, but token Kind is a string 
	if p.current().Kind != kind { //if our current token doesnt match the right object type (and this is mapped to string names)
		return false //return false thats it just return false
	}
	p.advance() //pos++ will only happen when true
	return true
}

func (p *Parser) expect(kind string) error {
	if !p.match(kind) { //if we cannot match the kind to a kind we give, give an error
		return fmt.Errorf("expected %s, found %q", kind, p.current().Text)
	}
	return nil //return no error
} 

//this kills, returns an error, the preivous can just suggest (skip) so if false, prerogative of the caller to dowhats next
//return value is an error, so usually the caller funciton would have err := expect(input)

// go issue, so if errors are their own objects do we pass them back to the original calling function (main?)
//thats if we save them in a variable (keep note of that), then we can always just keep passing
// but if not, error is simply discarded and main doesnt know what went wrong

func (p *Parser) Parse() (Expr, error) { 
	
	e, err := p.addition() //we get 2 values because addition has has 2 returns
	
	if err != nil {
		return nil, err
	}
	if p.current().Kind != "EOF" {
		return nil, fmt.Errorf("unexpected token %q", p.current().Text)
	}
	return e, nil
}

func (p *Parser) addition() (Expr, error) {
	
	e, err := p.multiplication() //cascade down
	
	if err != nil {
		return nil, err
	}
	for p.current().Kind == "PLUS" || p.current().Kind == "MINUS" {
		op := p.advance().Text
		r, er := p.multiplication()
		if er != nil {
			return nil, er
		}
		e = Binary{e, op, r}
	} 
	return e, nil
}

func (p *Parser) multiplication() (Expr, error) {
	
	e, err := p.unary() //keep going
	
	if err != nil {
		return nil, err
	}
	for {
		k := p.current().Kind
		if k != "STAR" && k != "SLASH" && k != "PERCENT" {
			break
		}
		op := p.advance().Text
		r, er := p.unary()
		if er != nil {
			return nil, er
		}
		e = Binary{e, op, r}
	}
	return e, nil
}

func (p *Parser) unary() (Expr, error) {
	
	if p.current().Kind == "PLUS" || p.current().Kind == "MINUS" { //the rest are loops this one is an if
		
		op := p.advance().Text //declare operation, instantiate as current rune (+ or -), then increment pos
		//get the operator

		//return unary(op, right) as per the interface
		
		r, err := p.unary() //done then we call it again until the starting token is no longer an operator

		//so right, calls itself cancels out the operator
		
		if err != nil {
			return nil, err
		} //if there is an error (which comes from our called funciton, we pass it back to main) as discussed
		
		return Unary{op, r}, nil //but if theres no error, return exp and these are the parameters (placed in {}) 
	}
	
	return p.power() //then return power if no unary (its a skip), we skip because if is completely optional
}

func (p *Parser) power() (Expr, error) {
	
	left, err := p.primary() //primary returns the leftside (base), everything before the caret
	//basically summarize the whole left side first
	
	if err != nil {
		return nil, err
	} //so yeah return the err everytime so we can bring it to main
	
	if p.match("CARET") { //so left (mandatory), caret and right (optional)
		right, er := p.unary() //if there happens to be a caret, parse the right (why unary rather than addition?)
		if er != nil {
			return nil, er
		}
		return Binary{left, "^", right}, nil //return struct{parameters}
	}
	return left, nil //i forgot , what if theres more?
}

//this is basically where we end, the last recursion before we go back up

func (p *Parser) primary() (Expr, error) {
	
	t := p.current()
	
	switch t.Kind {
		
	case "NUMBER":
		p.advance()
		v, _ := strconv.ParseFloat(t.Text, 64) //convert using strconv(string, datatype) (returns v, err) so now the number is an float64
		return Number{v}, nil //number is defined here, but why not plain, why object needed? so we can attach methods, namely the is exp
		
		//then it goes number so it can be placed as parameters for binex, returns back (everything is sorted already as expression {} object
		
	case "IDENT": //for both functions an variables
		p.advance()
		
		if p.match("LPAREN") { //this is funcitons only
			args := []Expr{} //declare a list of expressions (empty)
			
			if p.current().Kind != "RPAREN" { //as long as its not r paren, for at least 1 parameter
				
				for { //learn for loop syntax in go
					//ok so this is an infinite loop, break is our only hope
					a, err := p.addition() //call addition, set to a, p is the one that moves
					if err != nil {
						return nil, err
					} //if theres an error return it right away
					args = append(args, a) // so it appends whatever keeps going
					
//it CANNOT do postfix
so either number, number+/-number, but no operation with only one operand unless unary
//so it parses this but if it gets sin(5+) it reaches the add part but returns err
					
					if !p.match("COMMA") {
						break 
	//if not comma, get out, if comma, loop again
					}
				}
			}
			
			//skip here if no parameters
			//declare an err, expect only returns err? YES
			
			if err := p.expect("RPAREN"); err != nil {
				return nil, err
			} //if err nil, nvm

			//so it NEEDS to be a rparen
			return Call{t.Text, args}, nil //return as a call obj (map) with a list of args as values (pointers)
		}
		
		return Variable{t.Text}, nil //and if no parenthesis, its simply a variable
		
	case "LPAREN": //if just normal grouping (prio)
		p.advance()
		e, err := p.addition() //e is whats inside
		if err != nil {
			return nil, err
		} //return error if there is
		if err := p.expect("RPAREN"); err != nil {
			return nil, err
		} //error for if it ends, after the whole parse, no r paren
		return e, nil
	default:
		return nil, fmt.Errorf("expected a number, variable, or parenthesized expression")
	}//so if anything else, return error
}

// parsed completely 

//typecasting

// maps stuff like x to 5, pi to 3.14
type Environment map[string]float64
type Function func(float64) float64

//its type is a function (yes we can do that, lambda?)

type Evaluator struct {
	Vars      Environment
	Functions map[string]Function
} // universal so ALL variables are here

//one set of vars for all code, one set of functions, name, func

//create evaluator, same environment, returns the pointer to what you created

//and the fucntions are all the default functions

func NewEvaluator(vars Environment) *Evaluator {
	return &Evaluator{Vars: vars, Functions: map[string]Function{
		"sqrt": math.Sqrt, "abs": math.Abs, "sin": math.Sin,
		"cos": math.Cos, "tan": math.Tan, "log": math.Log10, "ln": math.Log,
	}}
}

func (e *Evaluator) Eval(expr Expr) (float64, error) {
	var result float64 //main part, this is what we return 

// declare n, string that being the type
//what are the types of expression?

	switch n := expr.(type) {
	case Number:
		result = n.Value //ezpz return as is if only number (x=5)
	case Variable:
		v, ok := e.Vars[n.Name]
		if !ok {
			return 0, fmt.Errorf("unknown variable %q", n.Name)
		}
		result = v
	case Unary:
		v, err := e.Eval(n.Right)
		if err != nil {
			return 0, err
		}
		if n.Op == "-" {
			result = -v
		} else {
			result = v
		}
	case Binary:
		l, err := e.Eval(n.Left)
		if err != nil {
			return 0, err
		}
		r, err := e.Eval(n.Right)
		if err != nil {
			return 0, err
		}
		switch n.Op {
		case "+":
			result = l + r
		case "-":
			result = l - r
		case "*":
			result = l * r
		case "/":
			if r == 0 {
				return 0, fmt.Errorf("cannot divide by zero")
			}
			result = l / r
		case "%":
			if r == 0 {
				return 0, fmt.Errorf("cannot modulo by zero")
			}
			result = math.Mod(l, r)
		case "^":
			result = math.Pow(l, r)
		}
	case Call:
		fn, ok := e.Functions[n.Name]
		if !ok {
			return 0, fmt.Errorf("unknown function %q", n.Name)
		}
		if len(n.Args) != 1 {
			return 0, fmt.Errorf("function %q expects one argument", n.Name)
		}
		v, err := e.Eval(n.Args[0])
		if err != nil {
			return 0, err
		}
		result = fn(v)
	default:
		return 0, fmt.Errorf("unsupported expression type")
	}
	if math.IsNaN(result) || math.IsInf(result, 0) {
		return 0, fmt.Errorf("result is not a finite real number")
	}
	return result, nil
}

type HistoryEntry struct{ Input, Result string }

type Calculator struct {
	vars    Environment
	history []HistoryEntry
}

func NewCalculator() *Calculator {
	return &Calculator{vars: Environment{"pi": math.Pi, "e": math.E}}
}

func format(v float64) string {
	if v == 0 {
		return "0"
	}
	return strconv.FormatFloat(v, 'f', -1, 64)
}

var assignmentRE = regexp.MustCompile(`^([a-zA-Z_][a-zA-Z0-9_]*)\s*=\s*(.+)$`)

func (c *Calculator) calculate(source string) (float64, error) {
	tokens, err := (&Lexer{input: source}).Tokenize()
	if err != nil {
		return 0, err
	}
	expr, err := (&Parser{tokens: tokens}).Parse()
	if err != nil {
		return 0, err
	}
	return NewEvaluator(c.vars).Eval(expr)
}

func (c *Calculator) evaluateLine(line string) (string, error) {
	if m := assignmentRE.FindStringSubmatch(line); m != nil {
		name, source := m[1], m[2]
		if name == "pi" || name == "e" {
			return "", fmt.Errorf("cannot overwrite constant %q", name)
		}
		v, err := c.calculate(source)
		if err != nil {
			return "", err
		}
		c.vars[name] = v
		out := format(v)
		c.history = append(c.history, HistoryEntry{line, out})
		return name + " = " + out, nil
	}
	v, err := c.calculate(line)
	if err != nil {
		return "", err
	}
	out := format(v)
	c.history = append(c.history, HistoryEntry{line, out})
	return out, nil
}

func (c *Calculator) showHelp() {
	fmt.Println(`Operations: + - * / % ^
Functions: sqrt, abs, sin, cos, tan, log, ln
Constants: pi, e
Assignment: x = 10
Commands: help, history, clear, variables, clearvars, test, experiments, exit
Trigonometric functions use radians. log is base 10; ln is natural logarithm.`)
}

func (c *Calculator) showHistory() {
	if len(c.history) == 0 {
		fmt.Println("No calculations yet.")
		return
	}
	for i, h := range c.history {
		fmt.Printf("%d. %s = %s\n", i+1, h.Input, h.Result)
	}
}

func (c *Calculator) showVariables() {
	keys := make([]string, 0, len(c.vars))
	for k := range c.vars {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	for _, k := range keys {
		fmt.Printf("%s = %s\n", k, format(c.vars[k]))
	}
}

func factorialRecursive(n int) int {
	if n <= 1 {
		return 1
	}
	return n * factorialRecursive(n-1)
}

func factorialIterative(n int) int {
	result := 1
	for i := 2; i <= n; i++ {
		result *= i
	}
	return result
}

func (c *Calculator) experiments() {
	fmt.Println("=== Go Concept Experiments ===")
	numbers := []int{1, 2, 3, 4, 5}
	squares := make([]int, len(numbers))
	for i, v := range numbers {
		squares[i] = v * v
	}
	fmt.Println("slice:", numbers, "squares:", squares)
	fmt.Println("recursive factorial(5):", factorialRecursive(5))
	fmt.Println("iterative factorial(5):", factorialIterative(5))
	multiplier := 3
	multiplyByThree := func(x int) int { return x * multiplier } // closure
	fmt.Println("closure multiplyByThree(7):", multiplyByThree(7))
	fmt.Println("TODO: compare pointer/value behavior, interfaces, goroutines, channels, allocations, and benchmarks.")
}

func (c *Calculator) tests() {
	tests := []struct {
		input string
		want  float64
	}{
		{"2 + 3", 5}, {"10 - 4", 6}, {"5 * 6", 30}, {"20 / 4", 5}, {"10 % 3", 1},
		{"2 ^ 8", 256}, {"2 + 3 * 4", 14}, {"(2 + 3) * 4", 20},
		{"2 ^ 3 ^ 2", 512}, {"-2^2", -4}, {"-5 * 2", -10}, {"sqrt(25)", 5},
		{"abs(-10)", 10}, {"sin(pi / 2)", 1},
	}
	passed := 0
	for _, t := range tests {
		v, err := c.calculate(t.input)
		if err == nil && math.Abs(v-t.want) < 1e-9 {
			passed++
			fmt.Println("PASS:", t.input)
		} else {
			fmt.Printf("FAIL: %s (want %v, got %v, err %v)\n", t.input, t.want, v, err)
		}
	}
	fmt.Printf("%d/%d tests passed.\n", passed, len(tests))
}

func (c *Calculator) Run() {
	fmt.Println("Go Calculator. Type 'help' for commands, 'exit' to quit.")
	scanner := bufio.NewScanner(os.Stdin)
	for {
		fmt.Print("> ")
		if !scanner.Scan() {
			return
		}
		line := strings.TrimSpace(scanner.Text())
		if line == "" {
			continue
		}
		switch strings.ToLower(line) {
		case "exit", "quit":
			fmt.Println("Goodbye.")
			return
		case "help":
			c.showHelp()
		case "history":
			c.showHistory()
		case "clear":
			c.history = nil
			fmt.Println("History cleared.")
		case "variables":
			c.showVariables()
		case "clearvars":
			c.vars = Environment{"pi": math.Pi, "e": math.E}
			fmt.Println("Variables cleared.")
		case "test":
			c.tests()
		case "experiments":
			c.experiments()
		default:
			out, err := c.evaluateLine(line)
			if err != nil {
				fmt.Println("Error:", err)
			} else {
				fmt.Println(out)
			}
		}
	}
}

func main() {
	NewCalculator().Run()
}

//not here i think but defer() is for asynch, place it anywhwere in the funciton and itll be the last to execute in the local scope
