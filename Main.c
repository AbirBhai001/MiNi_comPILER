/* mini_compiler.c
   Mini Compiler (educational) implementing 7 phases:
   - Lexer, Parser (recursive descent), AST, Semantic Analysis,
     Intermediate Code (TAC), Optimizations (fold/propagation/DCE),
     Pseudo-assembly generation.
   Compile: gcc -std=c99 -O2 -lm -o mini_compiler mini_compiler.c
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>

/* ---------------------------
   Lexer / Tokens
   --------------------------- */
typedef enum {
    T_END, T_ID, T_INT, T_FLOAT, T_SEMI, T_ASSIGN,
    T_PLUS, T_MINUS, T_STAR, T_SLASH,
    T_LP, T_RP, T_LBRACE, T_RBRACE,
    T_IF, T_ELSE, T_WHILE, T_PRINT,
    T_LT, T_GT, T_LE, T_GE, T_EQ, T_NE, T_COMMA
} TokenType;

typedef struct { TokenType type; char lex[128]; int line; } Token;
#define MAX_TOKENS 32768
Token tokens[MAX_TOKENS];
int ntok = 0, tpos = 0;

char *src = NULL;

/* helpers */
int startswith(const char *s) { return strncmp(src, s, strlen(s))==0; }

/* Simple lexer that reads entire input from a string 'src' */
void lex_all(const char *text) {
    free(src);
    src = strdup(text);
    int i = 0, line = 1;
    ntok = 0;
    while (src[i]) {
        char c = src[i];
        if (c=='\n') { line++; i++; continue; }
        if (isspace((unsigned char)c)) { i++; continue; }
        if (isalpha((unsigned char)c) || c=='_') {
            int j = 0; char buf[128];
            while (isalnum((unsigned char)src[i]) || src[i]=='_') buf[j++]=src[i++];
            buf[j]=0;
            Token tk; tk.line = line;
            if (strcmp(buf,"if")==0) tk.type=T_IF;
            else if (strcmp(buf,"else")==0) tk.type=T_ELSE;
            else if (strcmp(buf,"while")==0) tk.type=T_WHILE;
            else if (strcmp(buf,"print")==0) tk.type=T_PRINT;
            else { tk.type=T_ID; }
            strncpy(tk.lex, buf, sizeof(tk.lex)-1);
            tokens[ntok++]=tk;
            continue;
        }
        if (isdigit((unsigned char)c)) {
            int j=0; char buf[128]; int dot=0;
            while (isdigit((unsigned char)src[i]) || src[i]=='.') {
                if (src[i]=='.') dot=1;
                buf[j++]=src[i++];
            }
            buf[j]=0;
            Token tk; tk.line=line;
            tk.type = dot?T_FLOAT:T_INT;
            strncpy(tk.lex, buf, sizeof(tk.lex)-1);
            tokens[ntok++]=tk;
            continue;
        }
        /* multi-char ops */
        if (src[i]=='<' && src[i+1]=='=') { Token tk={T_LE,"<=",line}; tokens[ntok++]=tk; i+=2; continue; }
        if (src[i]=='>' && src[i+1]=='=') { Token tk={T_GE,">=",line}; tokens[ntok++]=tk; i+=2; continue; }
        if (src[i]=='=' && src[i+1]=='=') { Token tk={T_EQ,"==",line}; tokens[ntok++]=tk; i+=2; continue; }
        if (src[i]=='!' && src[i+1]=='=') { Token tk={T_NE,"!=",line}; tokens[ntok++]=tk; i+=2; continue; }

        Token tk; tk.line = line;
        switch (src[i]) {
            case ';': tk.type=T_SEMI; strcpy(tk.lex,";"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '=': tk.type=T_ASSIGN; strcpy(tk.lex,"="); ntok++; tokens[ntok-1]=tk; i++; break;
            case '+': tk.type=T_PLUS; strcpy(tk.lex,"+"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '-': tk.type=T_MINUS; strcpy(tk.lex,"-"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '*': tk.type=T_STAR; strcpy(tk.lex,"*"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '/': tk.type=T_SLASH; strcpy(tk.lex,"/"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '(': tk.type=T_LP; strcpy(tk.lex,"("); ntok++; tokens[ntok-1]=tk; i++; break;
            case ')': tk.type=T_RP; strcpy(tk.lex,")"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '{': tk.type=T_LBRACE; strcpy(tk.lex,"{"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '}': tk.type=T_RBRACE; strcpy(tk.lex,"}"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '<': tk.type=T_LT; strcpy(tk.lex,"<"); ntok++; tokens[ntok-1]=tk; i++; break;
            case '>': tk.type=T_GT; strcpy(tk.lex,">"); ntok++; tokens[ntok-1]=tk; i++; break;
            case ',': tk.type=T_COMMA; strcpy(tk.lex,","); ntok++; tokens[ntok-1]=tk; i++; break;
            default:
                fprintf(stderr,"Lexical error: unexpected character '%c' at line %d\n", src[i], line);
                i++;
        }
    }
    Token tend; tend.type = T_END; tend.line = line; strcpy(tend.lex,"EOF"); tokens[ntok++]=tend;
}

/* token access */
Token curtoken() { return tokens[tpos]; }
void advance() { if (tpos<ntok) tpos++; }
int accept(TokenType ty) { if (curtoken().type==ty) { advance(); return 1; } return 0; }
void expect(TokenType ty) { if (!accept(ty)) { fprintf(stderr,"Syntax error: expected token %d at token '%s' (line %d)\n", ty, curtoken().lex, curtoken().line); exit(1); } }

/* ---------------------------
   AST nodes & types
   --------------------------- */
typedef enum {NODE_STMT_LIST, NODE_ASSIGN, NODE_PRINT, NODE_IF, NODE_WHILE, NODE_BLOCK,
              NODE_BINOP, NODE_UNARY, NODE_CONST, NODE_ID} NodeKind;
typedef enum {TYPE_INT, TYPE_FLOAT, TYPE_UNKNOWN} TypeKind;

typedef struct AST {
    NodeKind kind;
    TypeKind vtype;
    char op[4];         /* operator or identifier text or const text */
    double num;         /* numeric value if const */
    struct AST *left, *right;
    struct AST *next;   /* for statement lists */
} AST;

AST* newNode(NodeKind k) {
    AST *n = calloc(1,sizeof(AST)); n->kind=k; n->vtype=TYPE_UNKNOWN; return n;
}

/* ---------------------------
   Parser (recursive descent)
   --------------------------- */
AST* parse_expr();

AST* parse_factor() {
    Token tk = curtoken();
    if (accept(T_INT) || accept(T_FLOAT)) {
        AST *c = newNode(NODE_CONST);
        strcpy(c->op, tk.lex);
        c->num = atof(tk.lex);
        c->vtype = (tk.type==T_INT?TYPE_INT:TYPE_FLOAT);
        return c;
    }
    if (accept(T_ID)) {
        AST *id = newNode(NODE_ID);
        strcpy(id->op, tk.lex);
        return id;
    }
    if (accept(T_LP)) {
        AST *e = parse_expr(); expect(T_RP); return e;
    }
    if (accept(T_PLUS) || accept(T_MINUS)) {
        AST *u = newNode(NODE_UNARY);
        strcpy(u->op, tk.lex);
        u->left = parse_factor();
        return u;
    }
    fprintf(stderr,"Syntax error: unexpected token '%s' (line %d) in factor\n", tk.lex, tk.line); exit(1);
}

AST* parse_term() {
    AST *n = parse_factor();
    while (curtoken().type==T_STAR || curtoken().type==T_SLASH) {
        Token tk = curtoken(); advance();
        AST *m = newNode(NODE_BINOP);
        strcpy(m->op, tk.lex);
        m->left = n; m->right = parse_factor();
        n = m;
    }
    return n;
}

AST* parse_add() {
    AST *n = parse_term();
    while (curtoken().type==T_PLUS || curtoken().type==T_MINUS) {
        Token tk = curtoken(); advance();
        AST *m = newNode(NODE_BINOP);
        strcpy(m->op, tk.lex);
        m->left = n; m->right = parse_term();
        n = m;
    }
    return n;
}

AST* parse_rel() {
    AST *n = parse_add();
    while (curtoken().type==T_LT || curtoken().type==T_GT || curtoken().type==T_LE || curtoken().type==T_GE) {
        Token tk = curtoken(); advance();
        AST *m = newNode(NODE_BINOP);
        strcpy(m->op, tk.lex);
        m->left = n; m->right = parse_add();
        n = m;
    }
    return n;
}

AST* parse_eq() {
    AST *n = parse_rel();
    while (curtoken().type==T_EQ || curtoken().type==T_NE) {
        Token tk = curtoken(); advance();
        AST *m = newNode(NODE_BINOP);
        strcpy(m->op, tk.lex);
        m->left = n; m->right = parse_rel();
        n = m;
    }
    return n;
}

AST* parse_expr() { return parse_eq(); }

AST* parse_stmt();

AST* parse_stmt_list() {
    AST *head = NULL, *tail = NULL;
    while (curtoken().type != T_RBRACE && curtoken().type != T_END) {
        AST *s = parse_stmt();
        if (!s) break;
        if (!head) head = tail = s; else { tail->next = s; tail = s; }
    }
    AST *list = newNode(NODE_STMT_LIST); list->left = head; return list;
}

AST* parse_stmt() {
    Token tk = curtoken();
    if (accept(T_SEMI)) { AST *n = newNode(NODE_STMT_LIST); return n; }
    if (accept(T_PRINT)) {
        expect(T_LP); AST *e = parse_expr(); expect(T_RP); expect(T_SEMI);
        AST *p = newNode(NODE_PRINT); p->left = e; return p;
    }
    if (accept(T_ID)) {
        AST *id = newNode(NODE_ID); strcpy(id->op, tk.lex);
        expect(T_ASSIGN);
        AST *rhs = parse_expr();
        expect(T_SEMI);
        AST *ass = newNode(NODE_ASSIGN); ass->left = id; ass->right = rhs; return ass;
    }
    if (accept(T_IF)) {
        expect(T_LP); AST *cond = parse_expr(); expect(T_RP);
        AST *then = parse_stmt();
        AST *ifn = newNode(NODE_IF); ifn->left = cond; ifn->right = then;
        if (accept(T_ELSE)) {
            AST *els = parse_stmt();
            AST *block = newNode(NODE_BLOCK); block->left = then; block->right = els;
            ifn->right = block;
        }
        return ifn;
    }
    if (accept(T_WHILE)) {
        expect(T_LP); AST *cond = parse_expr(); expect(T_RP);
        AST *body = parse_stmt();
        AST *w = newNode(NODE_WHILE); w->left = cond; w->right = body; return w;
    }
    if (accept(T_LBRACE)) {
        AST *lst = parse_stmt_list(); expect(T_RBRACE);
        AST *b = newNode(NODE_BLOCK); b->left = lst; return b;
    }
    fprintf(stderr,"Syntax error: unexpected token '%s' (line %d) in statement\n", tk.lex, tk.line); exit(1);
}

/* ---------------------------
   Symbol table & semantic analysis
   --------------------------- */
typedef struct Sym {
    char name[64];
    TypeKind type;
    int is_const;
    double const_val;
    struct Sym *next;
} Sym;
Sym *symtab = NULL;

Sym* lookup_sym(const char *name) {
    for (Sym *s=symtab; s; s=s->next) if (strcmp(s->name,name)==0) return s;
    return NULL;
}
Sym* insert_sym(const char *name) {
    Sym *s = lookup_sym(name); if (s) return s;
    s = calloc(1,sizeof(Sym)); strcpy(s->name, name); s->type = TYPE_UNKNOWN; s->is_const = 0; s->next = symtab; symtab = s; return s;
}

/* infer types and mark constants */
TypeKind infer_types(AST *n) {
    if (!n) return TYPE_UNKNOWN;
    switch (n->kind) {
        case NODE_CONST: return n->vtype;
        case NODE_ID: {
            Sym *s = lookup_sym(n->op);
            if (s) return s->type; else return TYPE_UNKNOWN;
        }
        case NODE_UNARY: {
            TypeKind t = infer_types(n->left); n->vtype = t; return t;
        }
        case NODE_BINOP: {
            TypeKind L = infer_types(n->left); TypeKind R = infer_types(n->right);
            TypeKind t = (L==TYPE_FLOAT || R==TYPE_FLOAT)? TYPE_FLOAT : TYPE_INT;
            n->vtype = t; return t;
        }
        case NODE_ASSIGN: {
            TypeKind rt = infer_types(n->right);
            Sym *s = insert_sym(n->left->op);
            s->type = (rt==TYPE_UNKNOWN?TYPE_INT:rt);
            if (n->right->kind==NODE_CONST) { s->is_const = 1; s->const_val = n->right->num; } else s->is_const = 0;
            return s->type;
        }
        case NODE_PRINT: return infer_types(n->left);
        case NODE_IF: infer_types(n->left); infer_types(n->right); return TYPE_UNKNOWN;
        case NODE_WHILE: infer_types(n->left); infer_types(n->right); return TYPE_UNKNOWN;
        case NODE_BLOCK: infer_types(n->left); return TYPE_UNKNOWN;
        case NODE_STMT_LIST: { AST *it = n->left; while (it) { infer_types(it); it = it->next; } return TYPE_UNKNOWN; }
        default: return TYPE_UNKNOWN;
    }
}

/* ---------------------------
   AST constant folding
   --------------------------- */
AST* fold_constants(AST *n) {
    if (!n) return NULL;
    if (n->kind==NODE_BINOP) {
        n->left = fold_constants(n->left);
        n->right = fold_constants(n->right);
        if (n->left && n->right && n->left->kind==NODE_CONST && n->right->kind==NODE_CONST) {
            double a=n->left->num, b=n->right->num, r=0; int ok=1;
            if (strcmp(n->op,"+")==0) r=a+b;
            else if (strcmp(n->op,"-")==0) r=a-b;
            else if (strcmp(n->op,"*")==0) r=a*b;
            else if (strcmp(n->op,"/")==0) { if (b==0) ok=0; else r=a/b; }
            else if (strcmp(n->op,"<")==0) r = (a<b);
            else if (strcmp(n->op,">")==0) r = (a>b);
            else if (strcmp(n->op,"<=")==0) r = (a<=b);
            else if (strcmp(n->op,">=")==0) r = (a>=b);
            else if (strcmp(n->op,"==")==0) r = (a==b);
            else if (strcmp(n->op,"!=")==0) r = (a!=b);
            if (ok) {
                AST *c = newNode(NODE_CONST); c->num = r; c->vtype = (floor(r)==r?TYPE_INT:TYPE_FLOAT);
                sprintf(c->op, "%g", r);
                return c;
            }
        }
    } else if (n->kind==NODE_UNARY) {
        n->left = fold_constants(n->left);
        if (n->left && n->left->kind==NODE_CONST) {
            double a = n->left->num, r = (strcmp(n->op,"-")==0 ? -a : a);
            AST *c = newNode(NODE_CONST); c->num = r; c->vtype = (floor(r)==r?TYPE_INT:TYPE_FLOAT); sprintf(c->op,"%g",r); return c;
        }
    } else if (n->kind==NODE_ASSIGN) n->right = fold_constants(n->right);
    else if (n->kind==NODE_PRINT) n->left = fold_constants(n->left);
    else if (n->kind==NODE_IF) { n->left = fold_constants(n->left); n->right = fold_constants(n->right); }
    else if (n->kind==NODE_WHILE) { n->left = fold_constants(n->left); n->right = fold_constants(n->right); }
    else if (n->kind==NODE_BLOCK || n->kind==NODE_STMT_LIST) {
        AST *prev=NULL, *it=n->left;
        while (it) {
            AST *next = it->next;
            AST *newit = fold_constants(it);
            if (prev==NULL) n->left = newit; else prev->next = newit;
            prev = newit;
            it = next;
        }
    }
    return n;
}

/* ---------------------------
   Three-Address Code (TAC)
   --------------------------- */
typedef struct {
    char op[16], a1[64], a2[64], res[64];
} Quad;
Quad *quads = NULL; int quadc=0, quadcap=0;
void emit(const char *op, const char *a1, const char *a2, const char *res) {
    if (quadc >= quadcap) { quadcap = quadcap?quadcap*2:1024; quads = realloc(quads, quadcap*sizeof(Quad)); }
    strncpy(quads[quadc].op, op, 15); strncpy(quads[quadc].a1, a1?a1:"", 63); strncpy(quads[quadc].a2, a2?a2:"", 63); strncpy(quads[quadc].res, res?res:"", 63);
    quadc++;
}
int tempcount=0, labelcount=0;
char* newtemp() { char *b = malloc(16); sprintf(b,"t%d",++tempcount); return b; }
char* newlabel() { char *b = malloc(16); sprintf(b,"L%d",++labelcount); return b; }

/* gen expr returns name (temp or var) */
char* gen_expr(AST *n) {
    if (!n) return strdup("");
    if (n->kind==NODE_CONST) {
        char buf[64]; if (floor(n->num)==n->num) sprintf(buf,"%lld",(long long)n->num); else sprintf(buf,"%g",n->num);
        char *t = newtemp(); emit("ldc", buf, "", t); return t;
    }
    if (n->kind==NODE_ID) { insert_sym(n->op); return strdup(n->op); }
    if (n->kind==NODE_UNARY) {
        char *v = gen_expr(n->left);
        char *t = newtemp();
        if (strcmp(n->op,"-")==0) emit("uminus", v, "", t); else emit("uplus", v, "", t);
        return t;
    }
    if (n->kind==NODE_BINOP) {
        char *l = gen_expr(n->left);
        char *r = gen_expr(n->right);
        char *t = newtemp();
        emit(n->op, l, r, t);
        return t;
    }
    return strdup("");
}

/* generate statements */
void gen_stmt(AST *n) {
    if (!n) return;
    if (n->kind==NODE_STMT_LIST) {
        AST *it = n->left; while (it) { gen_stmt(it); it = it->next; }
    } else if (n->kind==NODE_ASSIGN) {
        char *rhs = gen_expr(n->right);
        char *lhs = strdup(n->left->op);
        emit("assign", rhs, "", lhs);
    } else if (n->kind==NODE_PRINT) {
        char *v = gen_expr(n->left);
        emit("print", v, "", "");
    } else if (n->kind==NODE_BLOCK) {
        gen_stmt(n->left);
    } else if (n->kind==NODE_IF) {
        char *cond = gen_expr(n->left);
        char *Lelse = newlabel(), *Lend = newlabel();
        emit("ifz", cond, "", Lelse);
        /* then */
        if (n->right && n->right->kind==NODE_BLOCK) gen_stmt(n->right->left);
        else gen_stmt(n->right);
        emit("goto", "", "", Lend);
        emit("label", "", "", Lelse);
        /* else stored in block.right if present */
        if (n->right && n->right->kind==NODE_BLOCK && n->right->right) gen_stmt(n->right->right);
        emit("label", "", "", Lend);
    } else if (n->kind==NODE_WHILE) {
        char *Lstart = newlabel(), *Lend = newlabel();
        emit("label", "", "", Lstart);
        char *cond = gen_expr(n->left);
        emit("ifz", cond, "", Lend);
        gen_stmt(n->right);
        emit("goto", "", "", Lstart);
        emit("label", "", "", Lend);
    }
}

/* ---------------------------
   Simple Optimizations
   --------------------------- */

/* constant propagation: find ldc producer + assign to var  */
void opt_const_propagation() {
    /* find patterns: ldc -> tX ; assign tX -> var  => mark var constant */
    for (int i=0;i<quadc;i++) {
        if (strcmp(quads[i].op,"assign")==0) {
            /* find producer for arg1 */
            char *arg = quads[i].a1;
            for (int j=0;j<i;j++) {
                if (strcmp(quads[j].res,arg)==0 && strcmp(quads[j].op,"ldc")==0) {
                    /* set symbol */
                    Sym *s = lookup_sym(quads[i].res);
                    if (s) { s->is_const = 1; s->const_val = atof(quads[j].a1); }
                }
            }
        }
    }
    /* replace uses */
    for (int i=0;i<quadc;i++) {
        for (int k=0;k<2;k++) {
            char *a = (k==0?quads[i].a1:quads[i].a2);
            if (a && isalpha((unsigned char)a[0])) {
                Sym *s = lookup_sym(a);
                if (s && s->is_const) {
                    char buf[64]; sprintf(buf, "%g", s->const_val);
                    char *t = newtemp(); emit("ldc", buf, "", t);
                    if (k==0) strcpy(quads[i].a1, t); else strcpy(quads[i].a2, t);
                }
            }
        }
    }
}

/* constant folding on TAC */
void opt_const_folding() {
    for (int i=0;i<quadc;i++) {
        Quad *q = &quads[i];
        /* consider binary ops and comparisons */
        if (strcmp(q->op,"+")==0 || strcmp(q->op,"-")==0 || strcmp(q->op,"*")==0 || strcmp(q->op,"/")==0 ||
            strcmp(q->op,"<")==0 || strcmp(q->op,">")==0 || strcmp(q->op,"<=")==0 || strcmp(q->op,">=")==0 ||
            strcmp(q->op,"==")==0 || strcmp(q->op,"!=")==0) {
            double a,b; int fa=0, fb=0;
            /* look for producers */
            for (int j=0;j<i;j++) {
                if (strcmp(quads[j].res, q->a1)==0 && strcmp(quads[j].op,"ldc")==0) { a = atof(quads[j].a1); fa=1; }
                if (strcmp(quads[j].res, q->a2)==0 && strcmp(quads[j].op,"ldc")==0) { b = atof(quads[j].a1); fb=1; }
            }
            if (fa && fb) {
                double r=0; int ok=1;
                if (strcmp(q->op,"+")==0) r=a+b;
                else if (strcmp(q->op,"-")==0) r=a-b;
                else if (strcmp(q->op,"*")==0) r=a*b;
                else if (strcmp(q->op,"/")==0) { if (b==0) ok=0; else r=a/b; }
                else if (strcmp(q->op,"<")==0) r=(a<b);
                else if (strcmp(q->op,">")==0) r=(a>b);
                else if (strcmp(q->op,"<=")==0) r=(a<=b);
                else if (strcmp(q->op,">=")==0) r=(a>=b);
                else if (strcmp(q->op,"==")==0) r=(a==b);
                else if (strcmp(q->op,"!=")==0) r=(a!=b);
                if (ok) {
                    char buf[64]; sprintf(buf,"%g",r);
                    strcpy(q->op,"ldc"); strcpy(q->a1, buf); q->a2[0]=0;
                }
            }
        }
    }
}

/* dead code elimination */
void opt_dead_code_elim() {
    int *alive = calloc(quadc, sizeof(int));
    /* mark essential quads */
    for (int i=0;i<quadc;i++) {
        if (strcmp(quads[i].op,"print")==0 || strcmp(quads[i].op,"ifz")==0 || strcmp(quads[i].op,"goto")==0 || strcmp(quads[i].op,"label")==0) alive[i]=1;
    }
    int changed=1;
    while (changed) {
        changed=0;
        for (int i=0;i<quadc;i++) if (!alive[i]) {
            for (int j=0;j<quadc;j++) if (alive[j]) {
                if (strcmp(quads[j].a1, quads[i].res)==0 || strcmp(quads[j].a2, quads[i].res)==0) { alive[i]=1; changed=1; break; }
            }
        }
    }
    int w=0;
    for (int i=0;i<quadc;i++) if (alive[i] || strcmp(quads[i].op,"ldc")!=0) { if (w!=i) quads[w]=quads[i]; w++; }
    quadc = w;
    free(alive);
}

/* ---------------------------
   Utilities: print AST, symbol table, TAC, pseudo-assembly
   --------------------------- */

void print_ast(AST *n, int indent) {
    if (!n) return;
    for (int k=0;k<indent;k++) putchar(' ');
    switch (n->kind) {
        case NODE_STMT_LIST: printf("StmtList\n"); { AST *it = n->left; while (it) { print_ast(it, indent+2); it=it->next; } } break;
        case NODE_ASSIGN: printf("Assign\n"); print_ast(n->left, indent+2); print_ast(n->right, indent+2); break;
        case NODE_PRINT: printf("Print\n"); print_ast(n->left, indent+2); break;
        case NODE_IF: printf("If\n"); print_ast(n->left, indent+2); print_ast(n->right, indent+2); break;
        case NODE_WHILE: printf("While\n"); print_ast(n->left, indent+2); print_ast(n->right, indent+2); break;
        case NODE_BLOCK: printf("Block\n"); print_ast(n->left, indent+2); break;
        case NODE_BINOP: printf("BinOp %s\n", n->op); print_ast(n->left, indent+2); print_ast(n->right, indent+2); break;
        case NODE_UNARY: printf("Unary %s\n", n->op); print_ast(n->left, indent+2); break;
        case NODE_CONST: printf("Const %g\n", n->num); break;
        case NODE_ID: printf("ID %s\n", n->op); break;
        default: printf("Unknown\n");
    }
}

void print_symtab() {
    printf("\n--- Symbol Table ---\n");
    printf("Name\tType\tConst?\tValue\n");
    for (Sym *s = symtab; s; s=s->next) {
        printf("%s\t%s\t%s\t", s->name, (s->type==TYPE_INT?"int":(s->type==TYPE_FLOAT?"float":"unknown")), s->is_const?"yes":"no");
        if (s->is_const) printf("%g", s->const_val);
        printf("\n");
    }
}

void print_tac() {
    printf("\n--- Three Address Code (TAC) ---\n");
    for (int i=0;i<quadc;i++) {
        Quad *q = &quads[i];
        if (strcmp(q->op,"ldc")==0) printf("%3d: %s = %s\n", i, q->res, q->a1);
        else if (strcmp(q->op,"assign")==0) printf("%3d: %s = %s\n", i, q->res, q->a1);
        else if (strcmp(q->op,"print")==0) printf("%3d: print %s\n", i, q->a1);
        else if (strcmp(q->op,"ifz")==0) printf("%3d: ifz %s goto %s\n", i, q->a1, q->res);
        else if (strcmp(q->op,"goto")==0) printf("%3d: goto %s\n", i, q->res);
        else if (strcmp(q->op,"label")==0) printf("%3d: %s:\n", i, q->res);
        else if (strcmp(q->op,"uminus")==0) printf("%3d: %s = -%s\n", i, q->res, q->a1);
        else if (strcmp(q->op,"uplus")==0) printf("%3d: %s = +%s\n", i, q->res, q->a1);
        else printf("%3d: %s = %s %s %s\n", i, q->res, q->a1, q->op, q->a2);
    }
}

/* pseudo-assembly generator */
void gen_pseudo_asm() {
    printf("\n--- PSEUDO ASSEMBLY ---\n");
    for (int i=0;i<quadc;i++) {
        Quad *q=&quads[i];
        if (strcmp(q->op,"ldc")==0) printf("MOV %s, #%s\n", q->res, q->a1);
        else if (strcmp(q->op,"assign")==0) printf("MOV %s, %s\n", q->res, q->a1);
        else if (strcmp(q->op,"print")==0) printf("OUT %s\n", q->a1);
        else if (strcmp(q->op,"ifz")==0) printf("CMP %s, #0 ; if zero goto %s\n", q->a1, q->res);
        else if (strcmp(q->op,"goto")==0) printf("JMP %s\n", q->res);
        else if (strcmp(q->op,"label")==0) printf("%s:\n", q->res);
        else if (strcmp(q->op,"uminus")==0) printf("NEG %s, %s\n", q->res, q->a1);
        else printf("%s = %s %s %s\n", q->res, q->a1, q->op, q->a2);
    }
}

/* ---------------------------
   Main driver
   --------------------------- */

int main(int argc, char **argv) {
    if (argc < 2) {
        printf("Usage: %s <sourcefile>\n", argv[0]);
        printf("Example language features:\n");
        printf(" a = 10;\n b = 20.5;\n if (a < b) { print(a); } else { print(b); }\n");
        return 1;
    }
    /* read file */
    FILE *f = fopen(argv[1],"rb"); if (!f) { perror("fopen"); return 1; }
    fseek(f,0,SEEK_END); long sz = ftell(f); fseek(f,0,SEEK_SET);
    char *buf = malloc(sz+1); fread(buf,1,sz,f); buf[sz]=0; fclose(f);

    /* Lex */
    lex_all(buf);
    printf("\n--- LEXICAL TOKENS ---\n");
    for (int i=0;i<ntok;i++) printf("%3d: %-6d %-12s (line %d)\n", i, tokens[i].type, tokens[i].lex, tokens[i].line);

    /* Parse */
    tpos = 0;
    AST *root = parse_stmt_list();
    printf("\n--- PARSE TREE / AST ---\n");
    print_ast(root,0);

    /* Semantic analysis / type inference */
    infer_types(root);
    printf("\n--- AFTER TYPE INFERENCE (Symbol Table) ---\n");
    print_symtab();

    /* Constant folding on AST */
    root = fold_constants(root);
    /* re-infer */
    infer_types(root);
    printf("\n--- AST AFTER CONSTANT FOLDING ---\n");
    print_ast(root,0);

    /* Generate TAC */
    gen_stmt(root);
    printf("\n--- TAC BEFORE OPTIMIZATIONS ---\n"); print_tac();

    /* Optimizations */
    opt_const_propagation();
    opt_const_folding();
    opt_dead_code_elim();

    printf("\n--- TAC AFTER OPTIMIZATIONS ---\n"); print_tac();

    /* pseudo-assembly */
    gen_pseudo_asm();

    /* write TAC to file */
    FILE *out = fopen("tac.txt","w");
    for (int i=0;i<quadc;i++) {
        Quad *q=&quads[i];
        if (strcmp(q->op,"ldc")==0) fprintf(out,"%s = %s\n", q->res, q->a1);
        else if (strcmp(q->op,"assign")==0) fprintf(out,"%s = %s\n", q->res, q->a1);
        else if (strcmp(q->op,"print")==0) fprintf(out,"print %s\n", q->a1);
        else if (strcmp(q->op,"ifz")==0) fprintf(out,"ifz %s goto %s\n", q->a1, q->res);
        else if (strcmp(q->op,"goto")==0) fprintf(out,"goto %s\n", q->res);
        else if (strcmp(q->op,"label")==0) fprintf(out,"%s:\n", q->res);
        else fprintf(out,"%s = %s %s %s\n", q->res, q->a1, q->op, q->a2);
    }
    fclose(out);
    printf("\nTAC saved to tac.txt\n");

    free(buf);
    return 0;
}
