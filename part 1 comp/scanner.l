%{
    #include <stdio.h>
    #include <stdlib.h>
    #include <string.h>
    #include "y.tab.h"
    int yyerror(const char* s);
%}

%option yylineno

%%
int return INT;
bool return BOOL;
char return CHAR;
double return DOUBLE;
float return FLOAT;
string return STRING;
var return VAR;
"int*" return INTP;
"char*" return CHARP;
"double*" return DOUBLEP;
"float*" return FLOATP;
if return IF;
else return ELSE;
for return FOR;
while return WHILE;
public return PUBLIC;
private return PRIVATE;
static return STATIC;
"null" return EMPTY;
void return VOID;
do return DO;
"return" return RETURN;
"args>>" return ARGS;
"*" return MUL;
"&&" return AND;
"||" return OR;
"!" return NOT;
"==" return EQ;
">" return GREATER;
"<" return LESS;
">=" return GREATEREQ;
"<=" return LESSEQ;
"!=" return NOTEQ;
"&" return ADDRESS;
"<-" return ASSIGN;
"(" return OPENBRCK;
")" return CLOSEBRCK;
"{" return OPENBLOCK;
"}" return CLOSEBLOCK;


true return BOOLTRUE;
false return BOOLFALSE;
[-]?0[xX][0-9A-F]+|[0-9]+ { yylval.string = strdup(yytext); return INTNUM; }
[-]?[0-9]*\.?[0-9]+([Ee][+-]?[0-9]+)? { yylval.string = strdup(yytext); return DOUBLENUM; }
[-]?[0-9]+\.?[0-9]*[fF] { yylval.string = strdup(yytext); return FLOATNUM; }
\'(\\.|[^"\\])\' { yylval.string = strdup(yytext); return CHARVAL; }
\"(\\.|[^"\\])*\" { yylval.string = strdup(yytext); return STRINGVAL; }
[a-zA-Z]+[_0-9a-zA-Z]* { yylval.string = strdup(yytext); return VARNAME; }
"/*".*"*/" 
[\n \t]

. { return yytext[0]; }


%%