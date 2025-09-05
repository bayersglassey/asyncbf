
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <ctype.h>


#define BUFSIZE 2048
#define SOURCEDUMP_MSG "[row=%i col=%i pos=%i]"

typedef unsigned char cell;

enum bfaction {
    BF_ACTION_NONE,
    BF_ACTION_INPUT,
    BF_ACTION_OUTPUT,
    BF_ACTIONS
};

struct bfparser {
    const char *filename;
    FILE *file;
    int row;
    int col;
    int pos;
    int nextrow;
    int nextcol;
    int nextpos;
    bool verbose;
};

struct bfstate {
    FILE *in;
    FILE *out;
    cell mem[BUFSIZE];
    int pos;
    int maxpos;
    bool verbose;
};

struct bfop {
    int mov;
    int add;
    unsigned int action:2; /* enum bfaction */
    unsigned int is_tail:1;
    struct bfop *loop;
    struct bfop *next;

    /* For debugging, information about the token */
    int row;
    int col;
    int pos;
};


static void fprint_char(FILE *file, char c){
    if(isgraph(c)){
        fprintf(stderr, "'%c'", c);
    }else{
        fprintf(stderr, "%i", c);
    }
}


static int bfstate_init(struct bfstate *state, FILE *in, FILE *out){
    memset(state, 0, sizeof(*state));
    state->in = in;
    state->out = out;
    return 0;
}


static void bfstate_dump(struct bfstate *state, FILE *file){
    for(int i = 0; i < state->maxpos+1; i++){
        if(i == state->pos){
            fprintf(file, "|{%i}", state->mem[i]);
        }else{
            fprintf(file, "|%i", state->mem[i]);
        }
    }
    fputs("|\n", file);
}


static struct bfop *bfop_nextdepth(struct bfop *op, int *depth){
    if(op->loop){
        if(depth)(*depth)++;
        return op->loop;
    }else if(op->is_tail){
        while(op->is_tail){
            if(depth)(*depth)--;
            op = op->next;
        }
        return op->next;
    }else{
        return op->next;
    }
}


static struct bfop *bfop_next(struct bfop *op){
    return bfop_nextdepth(op, NULL);
}


static void bfop_free(struct bfop *op){
    while(op){
        struct bfop *next = bfop_next(op);
        bfop_free(op);
        op = next;
    }
}


static void fprint_tabs(FILE *file, int depth){
    for(int i = 0; i < depth; i++)fputs("  ", file);
}


static void parser_sourcedump(struct bfparser *parser, FILE *file){
    fprintf(file, SOURCEDUMP_MSG,
        parser->row+1, parser->col+1, parser->pos+1);
}


static void bfop_sourcedump(struct bfop *op, FILE *file){
    fprintf(file, SOURCEDUMP_MSG,
        op->row+1, op->col+1, op->pos+1);
}


static void bfop_dump(struct bfop *op, FILE *file){
    bfop_sourcedump(op, file);
    if(op->mov > 0)fprintf(file, " >%i", abs(op->mov));
    if(op->mov < 0)fprintf(file, " <%i", abs(op->mov));
    if(op->add > 0)fprintf(file, " +%i", abs(op->add));
    if(op->add < 0)fprintf(file, " -%i", abs(op->add));
    if(op->action == BF_ACTION_INPUT)fputs(" ,", file);
    if(op->action == BF_ACTION_OUTPUT)fputs(" .", file);
    if(op->loop)fputs(" [", file);
    if(op->is_tail)fputs(" ]", file);
    else if(op->next)fputs(" *", file);
    putc('\n', file);
}


static void bfop_dumpall(struct bfop *op, FILE *file){
    int depth = 0;
    while(op){
        fprint_tabs(file, depth);
        bfop_dump(op, file);
        op = bfop_nextdepth(op, &depth);
    }
}


static struct bfop *bfop_clone(struct bfop *op){
    struct bfop *op_ptr = malloc(sizeof(*op_ptr));
    if(!op_ptr){
        perror("malloc");
        return NULL;
    }
    *op_ptr = *op;
    return op_ptr;
}


static char bfparser_getc(struct bfparser *parser){
    char c = getc(parser->file);

    parser->row = parser->nextrow;
    parser->col = parser->nextcol;
    parser->pos = parser->nextpos;

    parser->nextpos++;
    if(c == '\n'){
        parser->nextrow++;
        parser->nextcol = 0;
    }else{
        parser->nextcol++;
    }

    return c;
}

static struct bfop *_bfparse(struct bfparser *parser, struct bfop *parent, int depth){
    #define SET_DEBUG_INFO() if(!op_has_debug_info){ \
        op.row = parser->row; \
        op.col = parser->col; \
        op.pos = parser->pos; \
        op_has_debug_info = true; \
    }
    #define CLONE_MINIMAL() { \
        if(parser->verbose){ \
            fprint_tabs(stderr, depth); \
            fprintf(stderr, "Cloning: "); \
            bfop_dump(&op, stderr); \
        } \
        last = bfop_clone(&op); \
        if(!last)goto err; \
        *next = last; \
    }
    #define CLONE() { \
        CLONE_MINIMAL() \
        next = &last->next; \
        op = op_template; \
        op_has_debug_info = false; \
    }
    #define CLONE_PARENT() { \
        /* Bit of a hack: we set op's loop to itself, just so that */ \
        /* bfop_dump will show it as having a loop. */ \
        /* ...except we decided not to, because then if we happen */ \
        /* to try and iterate over it, it'll be innnfinite. */ \
        /* op.loop = &op; */ \
        CLONE() \
    }
    struct bfop op_template; /* copied when building a new one */
    struct bfop op; /* building this one */
    bool op_has_debug_info = false; /* whether we should set row/col/pos */
    struct bfop *first = NULL; /* will return this one */
    struct bfop *last = NULL; /* end of the chain starting at first */
    struct bfop **next = &first; /* where next in chain will go */
    memset(&op_template, 0, sizeof(op_template));
    op = op_template;
    for(char c; (c = bfparser_getc(parser)) != EOF;){
        if(parser->verbose && isgraph(c)){
            fprint_tabs(stderr, depth);
            parser_sourcedump(parser, stderr);
            fputs(" Got: ", stderr);
            fprint_char(stderr, c);
            putc('\n', stderr);
        }
        if(c == ']')break;
        switch(c){
            case '<':
            case '>':
                if(op.add || op.action)CLONE()
                SET_DEBUG_INFO()
                if(c == '<')op.mov--;
                else op.mov++;
                break;
            case '-':
            case '+':
                if(op.action)CLONE()
                SET_DEBUG_INFO()
                if(c == '-')op.add--;
                else op.add++;
                break;
            case ',':
            case '.':
                if(op.action)CLONE()
                SET_DEBUG_INFO()
                op.action = c == ','? BF_ACTION_INPUT: BF_ACTION_OUTPUT;
                break;
            case '[':
                {
                    SET_DEBUG_INFO()
                    CLONE_PARENT()
                    struct bfop *loop = _bfparse(parser, last, depth+1);
                    if(!loop)goto err;
                }
                break;
            default: break;
        }
    }
    if(ferror(parser->file)){
        perror("getc");
        goto err;
    }
    if(!first || op.mov || op.add || op.action){
        /* Even if !(op.mov || op.add || op.action), we make at least
        one op, so that caller knows they're not getting NULL.
        This doesn't just double as a "secret error return value", it
        also means caller can eval us and get noop behaviour instead
        of NULL deref... */
        SET_DEBUG_INFO()
        CLONE_MINIMAL()
    }
    if(parent){
        last->is_tail = 1;
        last->next = parent;
        parent->loop = first;
    }
    return first;
err:
    bfop_free(first);
    return NULL;
}


static struct bfop *bfparse(const char *filename, FILE *file, bool verbose){
    struct bfparser parser;
    memset(&parser, 0, sizeof(parser));
    parser.filename = filename;
    parser.file = file;
    parser.verbose = verbose;
    struct bfop *op = _bfparse(&parser, NULL, 0);
    if(parser.verbose){
        fprintf(stderr, "Parsed!\n");
    }
    return op;
}


static int _bfexec(struct bfstate *state, struct bfop *op){
    int depth = 0;
    while(op){
        if(state->verbose){
            fprint_tabs(stderr, depth);
            bfstate_dump(state, stderr);
            fprint_tabs(stderr, depth);
            bfop_dump(op, stderr);
        }
        if(op->mov < 0 && op->mov < -state->pos){
            fprintf(stderr, "Tape head underflow (<0)\n");
            return 1;
        }else if(op->mov - BUFSIZE >= state->pos){
            fprintf(stderr, "Tape head overflow (>=%i)\n", BUFSIZE);
            return 1;
        }
        state->pos += op->mov;
        if(state->pos > state->maxpos)state->maxpos = state->pos;
        state->mem[state->pos] += op->add;
        switch(op->action){
            case BF_ACTION_INPUT:
                {
                    char c = getc(state->in);
                    if(ferror(state->in)){
                        perror("getc");
                        return 1;
                    }
                    state->mem[state->pos] = c == EOF? 0: c;
                }
                break;
            case BF_ACTION_OUTPUT:
                if(state->verbose){
                    fprint_tabs(stderr, depth);
                    bfop_sourcedump(op, stderr);
                    fprintf(stderr, " output -> ");
                    char out_c = state->mem[state->pos];
                    fprint_char(stderr, out_c);
                    putc('\n', stderr);
                }else{
                    putc(state->mem[state->pos], state->out);
                }
                break;
            default: break;
        }
        if(op->loop && state->mem[state->pos]){
            depth++;
            op = op->loop;
        }else if(op->is_tail){
            if(state->mem[state->pos]){
                op = op->next->loop;
            }else{
                depth--;
                op = op->next->next;
            }
        }else{
            op = op->next;
        }
    }
    return 0;
}


static int bfexec(struct bfop *op, FILE *in, FILE *out, bool verbose){
    struct bfstate state;
    if(bfstate_init(&state, in, out))return 1;
    state.verbose = verbose;
    return _bfexec(&state, op);
}


static void help(){
    fprintf(stderr,
        "Usage: asyncbf FILENAME [OPTIONS...]\n"
        "Options:\n"
        "  -h --help     Show this message\n"
        "  -D --dump     Dump the parsed program\n"
        "  -v --verbose  Dumps debug info while running programs\n"
    );
}


int main(int n_args, char **args){
    if(n_args < 2){
        help();
        return EXIT_FAILURE;
    }

    bool dump = false;
    bool verbose = false;
    for(int i = 2; i < n_args; i++){
        char *arg = args[i];
        if(!strcmp(arg, "-h") || !strcmp(arg, "--help")){
            help();
        }else if(!strcmp(arg, "-D") || !strcmp(arg, "--dump")){
            dump = true;
        }else if(!strcmp(arg, "-v") || !strcmp(arg, "--verbose")){
            verbose = true;
        }
    }

    const char *filename = args[1];
    FILE *file = fopen(filename, "r");
    if(!file){
        fprintf(stderr, "Couldn't open file: %s\n", filename);
        perror("fopen");
        return EXIT_FAILURE;
    }

    struct bfop *op = bfparse(filename, file, dump && verbose);
    if(!op)return EXIT_FAILURE;

    if(dump){
        bfop_dumpall(op, stderr);
        return EXIT_SUCCESS;
    }else{
        if(bfexec(op, stdin, stdout, verbose))return EXIT_FAILURE;
        return EXIT_SUCCESS;
    }
}
