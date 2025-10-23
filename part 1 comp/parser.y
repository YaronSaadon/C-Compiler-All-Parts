%{
    // Include necessary headers
    #include <stdio.h>
    #include <stdlib.h>
    #include <string.h>
    #include "lex.yy.c"
 
    // Function prototypes
    int yyerror(const char *s);
    int yylex(void);
 
    // Node structure definition
    typedef struct node {
        char* token;
        struct node* left;
        struct node* right;
    } node;
 
    // Node functions
    node* mknode(char* token, node* left, node* right);
    void printtree(node* tree);
 
    // Global VARs
    int level = 0;
    int newLine = 0;
    int func = 0;
%}
 
// Union definition for tokens
%union {
    struct node* node;
    char* string;
}
 
// Token definitions
%token <string>  IF ELSE FOR DO WHILE
%token <string> RETURN PRIVATE STATIC PUBLIC
%token <string> BOOL STRING CHARP CHAR INT INTP DOUBLE DOUBLEP FLOAT FLOATP EMPTY
%token <string> AND ADDRESS EQ ASSIGN OR GREATEREQ GREATER LESSEQ LESS NOTEQ NOT
%token <string>  MUL
%token <string> INTNUM DOUBLENUM FLOATNUM CHARVAL STRINGVAL VARNAME BOOLTRUE BOOLFALSE
%token <string> OPENBRCK CLOSEBRCK OPENBLOCK CLOSEBLOCK
%token <string> MAIN PROCEDURE ARGS VOID VAR
%type <node> func_args arg_list id_list id_types func_type func expr funckind start s primary_expression
%type <node> ifs loops condition ANDOR cond operator public funcCall funcVar assignNew assOption varExpr amp ptrExpr declarationString strop declaration
// Operator precedence

%left '+' '-'
%left '*' '/'
 
// Grammar rules
%%
start:
    s {printtree(mknode("CODE",$1,NULL)) ;}
    ;

s: s declaration {$$ = mknode("declaration",$1,$2); }
    |{$$ = mknode("EMPTY",NULL,NULL);}
    |s declarationString {$$ = mknode("declarationString",$1,$2);}
    |s assignNew ';' {$$ = mknode("next",$1,$2);}
    |s func {$$ = mknode("next",$1,$2);}
    |s funcCall ';' {$$ = mknode("FUNCCALL",$1,$2);}
    |s loops {$$ = mknode("loop",$1,$2);}
    |s ifs {$$ = mknode("next",$1,$2);}
    ;


ifs: IF OPENBRCK condition CLOSEBRCK OPENBLOCK s CLOSEBLOCK {$$ =mknode("IF",$3,mknode("BLOCK",$6,NULL)); }
    | IF OPENBRCK condition CLOSEBRCK assignNew ';' {$$ = mknode("IF",$3,$5);}
    | IF OPENBRCK condition CLOSEBRCK OPENBLOCK s CLOSEBLOCK ELSE OPENBLOCK s CLOSEBLOCK {$$ =mknode("IF-ELSE",$3,mknode("BLOCK",$6,mknode("BLOCK",$10,NULL))); }
    | IF OPENBRCK condition CLOSEBRCK assignNew ';' ELSE assignNew ';' 
    {$$ = mknode("IF-ELSE",mknode("BLOCK",$3,$5),mknode("BLOCK",$8,NULL));}
    | IF OPENBRCK condition CLOSEBRCK OPENBLOCK s CLOSEBLOCK ELSE assignNew ';' 
    {$$ = mknode("IF-ELSE",mknode("BLOCK",$3,$6),mknode("BLOCK",$9,NULL));}
    ;

loops:FOR OPENBRCK assignNew ';' condition ';' assignNew CLOSEBRCK assignNew ';' 
    {$$ = mknode("FOR",mknode("next",mknode("next",$3,$5),$7),$9);}
    | FOR OPENBRCK assignNew ';'condition ';' assignNew CLOSEBRCK OPENBLOCK s CLOSEBLOCK 
    {$$ = mknode("FOR",mknode("next",mknode("next",$3,$5),$7),$10);}
    | WHILE OPENBRCK condition CLOSEBRCK assignNew ';'
    {$$ = mknode("WHILE",$3,$5);}
    | WHILE OPENBRCK condition CLOSEBRCK OPENBLOCK s CLOSEBLOCK
    {$$ = mknode("WHILE",$3,$6);}
    | DO OPENBLOCK s CLOSEBLOCK WHILE OPENBRCK condition CLOSEBRCK ';'
    {$$ = mknode("DO-WHILE",$3,$7);}
    ;


condition:cond {$$ = mknode("CONDITIONS",$1,NULL);}
    |cond ANDOR condition {$$ = mknode("CONDITIONS",mknode("next",$1,$2),$3);}
    |NOT cond {$$ = mknode("CONDITIONS",mknode("!",$2,NULL),NULL);}
    |NOT cond ANDOR condition {$$ = mknode("CONDITIONS",mknode("!",$2,$3),$4);}
    ;


ANDOR:AND {$$ = mknode($1,NULL,NULL);}
    |OR {$$ = mknode($1,NULL,NULL);}
    ;

cond:expr operator expr {$$ = mknode($2->token,$1,$3);}
    |BOOLTRUE {$$ = mknode("TRUE",NULL,NULL);}
    |BOOLFALSE {$$ = mknode("FALSE",NULL,NULL);}
    ;

operator: GREATER {$$ = mknode(">",NULL,NULL);}
    |GREATEREQ {$$ = mknode(">=",NULL,NULL);}
    |LESS {$$ = mknode("<",NULL,NULL);}
    |LESSEQ {$$ = mknode("<=",NULL,NULL);}
    |EQ {$$ = mknode("==",NULL,NULL);}
    |NOTEQ {$$ = mknode("!=",NULL,NULL);}
    ;

funcCall:VARNAME OPENBRCK funcVar CLOSEBRCK {$$ = mknode($1,$3,NULL);}
    | VARNAME OPENBRCK CLOSEBRCK {$$ = mknode($1,NULL,NULL);}
    ;

funcVar:varExpr ',' funcVar {$$ = mknode("next",$1,$3);}
    | varExpr {$$ = mknode("next",$1,NULL);}
    ;
    
assignNew:VARNAME ASSIGN assOption {$$ = mknode("ASS",mknode($1,NULL,NULL),$3);}
    | VARNAME'['expr']' ASSIGN expr {$$ = mknode("ASS",mknode($1,NULL,NULL),$6);}
    | MUL VARNAME ASSIGN assOption {$$ = mknode("ASS",mknode($2,NULL,NULL),$4);}
    | VARNAME ASSIGN funcCall {$$ = mknode("ASS",mknode($1,NULL,NULL),$3);}
    ;
assOption:expr {$$ = mknode("next",$1,NULL);}
    | amp {$$ = mknode("next",$1,NULL);}
    | ptrExpr {$$ = mknode("next",$1,NULL);}
    ;

ptrExpr: MUL VARNAME {$$ = mknode("*",mknode($2,NULL,NULL), NULL);}
    | MUL OPENBRCK expr CLOSEBRCK  {$$ = mknode("*(",$3,mknode(")",NULL,NULL));}
    ;

varExpr: primary_expression {$$ = mknode($1->token,NULL,NULL);}
    | VARNAME {$$ = mknode($1,NULL,NULL);}
    ;

amp: ADDRESS VARNAME {$$ = mknode("&",mknode($2,NULL,NULL),NULL);}
    |ADDRESS VARNAME '['expr']' {$$ = mknode("&",mknode($2,NULL,NULL),NULL); }
    ;

primary_expression:
    INTNUM { $$ = mknode($1, NULL, NULL);  }
    |DOUBLENUM { $$ = mknode($1, NULL, NULL); }
    |FLOATNUM { $$ = mknode($1, NULL, NULL); }
    |CHARVAL { $$ = mknode($1, NULL, NULL); }
    |STRINGVAL { $$ = mknode($1, NULL, NULL); }
    |BOOLTRUE { $$ = mknode($1, NULL, NULL); }
    |BOOLFALSE { $$ = mknode($1, NULL, NULL); }
    ;

expr: 
     expr '+' varExpr 
    { $$ = mknode("+", $1, $3); }
    | expr '-' varExpr 
    { $$ = mknode("-", $1, $3); }
    | expr MUL varExpr 
    { $$ = mknode("*", $1, $3); }
    | expr '/' varExpr
    { $$ = mknode("/", $1, $3); }
    | varExpr 
    { $$ = mknode($1->token, NULL, NULL); }
    | '|'VARNAME '|'
    { $$ = mknode("|",mknode($2,mknode("|",NULL,NULL),NULL) , NULL); }
    ;FUNC


declarationString:STRING strop';' {$$ = mknode("string",$2,NULL);}
    ;

strop: VARNAME '['INTNUM']' {$$ = mknode($1,mknode($3,NULL,NULL),NULL);}
    | VARNAME '['INTNUM']'','strop {$$ = mknode($1,mknode($3,NULL,NULL),$6);}
    | VARNAME '['INTNUM']' ASSIGN STRINGVAL {$$ = mknode($1,mknode($3,NULL,NULL),mknode("ASS",mknode($6,NULL,NULL),NULL));}
    | VARNAME '['INTNUM']' ASSIGN STRINGVAL ',' strop {$$ = mknode($1,mknode($3,NULL,NULL),mknode("ASS",mknode($6,NULL,NULL),$8));}
    ;


declaration: 
    VAR id_types ':' id_list ';'  
    { $$ = mknode("VAR", $2, $4);}
    ;

id_list: 
    VARNAME 
    { $$ = mknode($1, NULL, NULL); }
    | VARNAME ',' id_list  
    { $$ = mknode($1,$3,NULL); }
    | VARNAME ASSIGN primary_expression { $$=mknode("ASS", mknode($1,NULL,NULL), $3); } 
    | VARNAME ASSIGN primary_expression ',' id_list { $$ = mknode("ASS", mknode($1,$3,NULL), $5); }
    ;

id_types: 
    BOOL { $$ = mknode("BOOL", NULL, NULL); }
    | CHAR { $$ = mknode("CHAR", NULL, NULL); }
    | INT { $$ = mknode("INT", NULL, NULL); }
    | DOUBLE { $$ = mknode("DOUBLE", NULL, NULL); }
    | FLOAT { $$ = mknode("FLOAT", NULL, NULL); }
    | STRING { $$ = mknode("STRING", NULL, NULL); }
    | INTP { $$ = mknode("INT*", NULL, NULL); }
    | DOUBLEP { $$ = mknode("DOUBLE*", NULL, NULL); }
    | FLOATP { $$ = mknode("FLOAT*", NULL, NULL); }
    | CHARP { $$ = mknode("CHAR*", NULL, NULL); }
    ;

 
 // UP TO HERE
 

func: 
    public func_type VARNAME OPENBRCK func_args CLOSEBRCK funckind OPENBLOCK s CLOSEBLOCK
    { $$ = mknode("FUNC",mknode($3,$7,$1),mknode("next",$5,mknode("RETURN VOID",mknode("BODY",$9,NULL),NULL)));}
    |
    public func_type VARNAME OPENBRCK func_args CLOSEBRCK funckind OPENBLOCK s RETURN expr ';' CLOSEBLOCK
    { $$ = mknode("FUNC",mknode($3,$7,$1),mknode("next",$5,mknode("RET",$2,mknode("BODY",$9,mknode("RET",$11,NULL)))));}
    ;
 

func_type: 
    BOOL { $$ = mknode("BOOL ", NULL, NULL); }
    | CHAR { $$ = mknode("CHAR ", NULL, NULL); }
    | INT { $$ = mknode("INT ", NULL, NULL); }
    | DOUBLE { $$ = mknode("DOUBLE ", NULL, NULL); }
    | FLOAT { $$ = mknode("FLOAT ", NULL, NULL); }
    | STRING { $$ = mknode("STRING ", NULL, NULL); }
    | INTP { $$ = mknode("INT* ", NULL, NULL); }
    | DOUBLEP { $$ = mknode("DOUBLE* ", NULL, NULL); }
    | FLOATP { $$ = mknode("FLOAT*", NULL, NULL); }
    | CHARP { $$ = mknode("CHAR*", NULL, NULL); }
    | VOID { $$ = mknode("VOID", NULL, NULL); }
    ;

func_args: 
    ARGS arg_list { $$ = mknode("ARGS",$2,NULL); }
    | { $$ = mknode("ARGS NONE",NULL,NULL); }
    ;
 
arg_list: 
    id_types ':' id_list ';' arg_list 
    { $$ = mknode("next", $1, mknode("next", $3, $5)); }
    | id_types ':' id_list 
    { $$ = mknode("next", $1, mknode("next", $3, NULL)); }
    ;


public: PUBLIC {$$ = mknode("PUBLIC",NULL,NULL);}
        | PRIVATE {$$ = mknode("PRIVATE",NULL,NULL);}
        ;


funckind:
    ':' STATIC
    {$$ = mknode("STATIC",NULL,NULL);}
    |{$$ = mknode("NON-STATIC",NULL,NULL);}
    ;
 

%%
 
int main(){
    return yyparse();
}

// Error handling function
int yyerror(const char *s) {
    printf("Error: %s\n", s);
    return 1;
}
 
int yywrap(){return 1;}

// Create a new node
node* mknode(char* token, node* left, node* right) {
    node* newnode = (node*)malloc(sizeof(node));
    newnode->token = strdup(token);
    newnode->left = left;
    newnode->right = right;
    return newnode;
}
 
// Print the tree structure
void printtree(node* tree) {
    if(!strcmp(tree->token,"EMPTY"))
        return;
        
        int hasSon = (tree->left || tree->right);

        if(strcmp(tree->token,"next")){
            for (int i = 0; i < level; i++) printf("    "); 

        
            if (!hasSon)
                
                printf("%s", tree->token);
            else
                printf("(%s\n", tree->token);

            if (tree->left) {
                printtree(tree->left);
            }
            
            if (tree->right) {
                printtree(tree->right);
            }

            if(hasSon){
                for (int i = 0; i < level; i++) 
                    printf("    ");
                printf(")\n");
            }
            else{
               printf("\n");
            }


        }
        else{
            
            if (tree->left) {
            level++;
            printtree(tree->left);
            level--;
            }
            
            if (tree->right) {
            level++;
            printtree(tree->right);
            level--;
            }
        
        
            if(hasSon){
                for (int i = 0; i < level; i++) 
                    printf("    ");
                printf(")\n");
            }
            
            else{
               printf("\n");
            }
        }

        
        
        
    
}
 