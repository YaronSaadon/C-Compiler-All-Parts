\# C Compiler Project



A multi-stage compiler written in \*\*C\*\*, using \*\*Flex\*\* and \*\*Yacc\*\* for lexical and syntactic analysis.



\## Project Overview



This project is developed in \*\*three main stages\*\*, each building upon the previous one:



\### 1. Lexical Analysis

Implements the foundation of the compiler by defining \*\*basic language tokens\*\* such as keywords (`int`, `return`, etc.), operators, and identifiers using \*\*Flex\*\*.  

This stage ensures that the compiler can recognize valid words and symbols in the source code.



\### 2. Syntax \& Semantic Analysis

Adds \*\*grammar rules and logic\*\* through \*\*Yacc\*\*.  

Here, the compiler begins to understand how tokens combine to form valid statements and expressions, while also checking for \*\*semantic correctness\*\* (e.g., type consistency, variable declarations).



\### 3. Full Compilation

Integrates all previous stages into a complete compiler pipeline — capable of \*\*parsing\*\*, \*\*analyzing\*\*, and \*\*executing or translating\*\* C code correctly.  

At this point, the compiler handles functions, semantics, and produces meaningful output.



---



🛠 \*\*Technologies Used:\*\*  

\- C  

\- Flex (Lexical Analyzer)  

\- Yacc (Parser Generator)  



---



📚 \*\*Author:\*\*  

Yaron – Software Engineer  



