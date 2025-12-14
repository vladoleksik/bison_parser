%define lr.type lalr

%start E

%token PLUS
%token TIMES
%token LPAREN
%token RPAREN
%token A

%%

E: T
 | E PLUS T
 ;
T: F
 | T TIMES F
 ;
F: A
 | LPAREN E RPAREN
 ;

%%
