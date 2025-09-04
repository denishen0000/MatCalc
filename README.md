# MatCalc  

**Matrix-Oriented Programming Language**  

MatCalc is a domain-specific programming language designed for intuitive matrix input and computation. Unlike traditional programming languages that expect linear, one-dimensional input, MatCalc allows users to write matrices exactly as they appear on paper using `row{...}` and `col{...}` constructs. Matrix operations such as addition, multiplication, and transpose (`^T`) are built into the language, enabling concise and mathematically natural code.  

---

## Features  

- **Paper-like Matrix Input**  
  - Define matrices row by row (`row{...}`) or column by column (`col{...}`).   

- **Built-in Matrix Operations**  
  - Addition (`+`), subtraction (`-`), multiplication (`*`), and transpose (`^T`).  
  - Natural operator precedence for clean expressions.  
  
- **Variables & Assignments**  
  - Assign matrices or expressions to variables with `:=`.  
  - Chain expressions with `;`.  

---

## Examples  

Run any example with:  
```bash
dotnet run <filename.matcalc>
```

**Example 1: Matrix Addition**  
```matcalc
row{1,0}row{1,0} + row{1,0}row{1,0}
```
Output:  
```
| 2 0 |
| 2 0 |
```

**Example 2: Variable Assignment & Multiplication**  
```matcalc
x := row{1,0,1,1}row{1,0,1,1}row{2,2,2,2}row{2,2,2,2} 
     * col{1,2,2,2}col{2,2,2,2}col{2,2,2,2}col{1,1,1,1};
x
```
Output:  
```
|  5  6  6  3 |
|  5  6  6  3 |
| 14 16 16  8 |
| 14 16 16  8 |
```

**Example 3: Using Variables**  
```matcalc
x := row{1,0}row{0,1};
y := row{2,0}row{0,2};
z := x + y
```
Output:  
```
| 3 0 |
| 0 3 |
```

---

## Language Concepts  

- **Primitives:** Numbers (`0-9`), identifiers, keywords (`row`, `col`).  
- **Matrices:** Nested lists stored as rows or columns.  
- **Operators:**  
  - `+` / `-` → element-wise addition/subtraction.  
  - `*` → matrix multiplication (dimension-checked).  
  - `^T` → transpose.  
- **Assignment:** `x := <expr>` binds a matrix expression to a variable.  
- **Sequencing:** `<expr>; <expr>` evaluates expressions in order.  

---

## Formal Syntax (Simplified)  

```
<expr>     ::= <expr> ; <expr> | <expr> + <expr> | <expr> - <expr>
             | <expr> * <expr> | <expr>T | (<expr>)
             | <assign> | <matrix> | <var>

<assign>   ::= <var> := <expr>
<matrix>   ::= <rows> | <cols>
<rows>     ::= row{<rowinner>}+
<cols>     ::= col{<colinner>}+
```

---

## Authors  

- Denis Sotnichenko  
- Yukina Yamaguchi  

Project for **CSCI 334: Principles of Programming Languages, Spring 2025**.  
