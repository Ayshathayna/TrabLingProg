
{
module Parser where
import Lexer
}

%name parser
%tokentype { Token }
%error { parseError }

%token
    num       { TokNum $$ }
    id        { TokId $$ }
    true      { TokTrue }
    false     { TokFalse }

    '+'       { TokSum }
    '-'       { TokSub }
    '*'       { TokMult }
    '/'       { TokDiv }

    '=='      { TokEqual }
    '<'       { TokLess }
    '>'       { TokGreater }

    '&&'      { TokAnd }
    '||'      { TokOr }
    '!'       { TokNot }

    if        { TokIf }
    then      { TokThen }
    else      { TokElse }

    let       { TokLet }
    in        { TokIn }
    '='       { TokAssign }

    '('       { TokOpenPar }
    ')'       { TokClosePar }
    ','       { TokComma }

    ':'       { TokColon }
    '->'      { TokArrow }
    lambda    { TokLambda }

    intType   { TokInt }
    boolType  { TokBool }

%left LOW
%left '||'
%left '&&'
%nonassoc '==' '<' '>'
%left '+' '-'
%left '*' '/'
%left num id true false '!' '('

%%

Exp: LetExp
        { $1 }

LetExp: let id '=' Exp in Exp
        { Let $2 $4 $6 }
    | IfExp
        { $1 }

IfExp: if Exp then Exp else Exp
        { If $2 $4 $6 }
    | LambdaExp
        { $1 }

LambdaExp: lambda id ':' Type '->' Exp
        { Lam $2 $4 $6 }
    | OrExp
        { $1 }

OrExp: OrExp '||' AndExp
        { Or $1 $3 }
    | AndExp %prec '||'
        { $1 }

AndExp: AndExp '&&' CompExp
        { And $1 $3 }
    | CompExp %prec '&&'
        { $1 }

CompExp: AddExp '==' AddExp %prec '=='
        { Equal $1 $3 }
    | AddExp '<' AddExp %prec '<'
        { Less $1 $3 }
    | AddExp '>' AddExp %prec '>'
        { Greater $1 $3 }
    | AddExp %prec '&&'
        { $1 }

AddExp: AddExp '+' MultExp
        { Sum $1 $3 }
    | AddExp '-' MultExp
        { Sub $1 $3 }
    | MultExp %prec '=='
        { $1 }

MultExp: MultExp '*' AppExp
        { Mult $1 $3 }
    | MultExp '/' AppExp
        { Div $1 $3 }
    | AppExp %prec '*'
        { $1 }

AppExp: AppExp Atom
        { App $1 $2 }
    | Atom
        { $1 }

Atom: num
        { Num $1 }
    | true
        { Boolean True }
    | false
        { Boolean False }
    | id
        { Var $1 }
    | '!' Atom
        { Not $2 }
    | '(' Exp ',' TupleElems ')'
        { Tuple ($2 : $4) }
    | '(' Exp ')'
        { $2 }
TupleElems
    : Exp
        { [$1] }
    | TupleElems ',' Exp
        { $1 ++ [$3] }
Type
    : intType
        { TInt }
    | boolType
        { TBool }
    | '(' Type ')'
        { $2 }
    | '(' Type ',' TupleTypes ')'
        { TTuple ($2 : $4) }

TupleTypes
    : Type
        { [$1] }
    | TupleTypes ',' Type
        { $1 ++ [$3] }
{
    

parseError :: [Token] -> a
parseError _ = error "Erro sintatico!"

}
