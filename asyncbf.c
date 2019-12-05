
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <ctype.h>


#define BUFSIZE 2048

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
};

struct bfstate {
    FILE *in;
    FILE *out;
    int mem[BUFSIZE];
    int pos;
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


static int bfstate_init(struct bfstate *state, FILE *in, FILE *out){
    memset(state, 0, sizeof(*state));
    state->in = in;
    state->out = out;
    return 0;
}


static struct bfop *bfop_next(struct bfop *op){
    if(op->loop)return op->loop;
    if(op->is_tail)return op->next->next;
    return op->next;
}


static struct bfop *bfop_nextdepth(struct bfop *op, int *depth){
    if(op->loop){
        (*depth)++;
        return op->loop;
    }else if(op->is_tail){
        (*depth)--;
        return op->next->next;
    }else{
        return op->next;
    }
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


static void bfop_sourcedump(struct bfop *op, FILE *file){
    fprintf(file, "[row=%i col=%i pos=%i]",
        op->row+1, op->col+1, op->pos+1);
}


static void bfop_dump(struct bfop *op, FILE *file){
    bfop_sourcedump(op, file);
    fprintf(file, ": mov=%i add=%i action=%i loop=%c is_tail=%i\n",
        op->mov, op->add, op->action, op->loop? 'y': 'n', op->is_tail);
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
    parser->pos++;
    if(c == '\n'){
        parser->row++;
        parser->col = 0;
    }else{
        parser->col++;
    }
    return c;
}

static struct bfop *_bfparse(struct bfparser *parser, struct bfop *parent){
    #define SET_DEBUG_INFO() { \
        op.row = parser->row; \
        op.col = parser->col; \
        op.pos = parser->pos; \
    }
    #define CLONE_MINIMAL() { \
        last = bfop_clone(&op); \
        if(!last)goto err; \
        *next = last; \
    }
    #define CLONE() { \
        CLONE_MINIMAL() \
        next = &last->next; \
        op = op_template; \
        SET_DEBUG_INFO() \
    }
    struct bfop op_template; /* copied when building a new one */
    struct bfop op; /* building this one */
    struct bfop *first = NULL; /* will return this one */
    struct bfop *last = NULL; /* end of the chain starting at first */
    struct bfop **next = &first; /* where next in chain will go */
    memset(&op_template, 0, sizeof(op_template));
    op = op_template;
    for(char c; (c = bfparser_getc(parser)) != EOF && c != ']';){
        switch(c){
            case '<':
            case '>':
                if(op.add || op.action)CLONE()
                else if(!op.pos)SET_DEBUG_INFO()
                if(c == '<')op.mov--;
                else op.mov++;
                break;
            case '-':
            case '+':
                if(op.action)CLONE()
                else if(!op.pos)SET_DEBUG_INFO()
                if(c == '-')op.add--;
                else op.add++;
                break;
            case ',':
            case '.':
                if(op.action)CLONE()
                else if(!op.pos)SET_DEBUG_INFO()
                op.action = c == ','? BF_ACTION_INPUT: BF_ACTION_OUTPUT;
                break;
            case '[':
                {
                    if(!op.pos)SET_DEBUG_INFO()
                    CLONE()
                    struct bfop *loop = _bfparse(parser, last);
                    if(!loop)goto err;
                    last->loop = loop;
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
        if(!op.pos)SET_DEBUG_INFO()
        CLONE_MINIMAL()
    }
    if(parent){
        last->is_tail = 1;
        last->next = parent;
    }
    return first;
err:
    bfop_free(first);
    return NULL;
}


static struct bfop *bfparse(const char *filename, FILE *file){
    struct bfparser parser;
    memset(&parser, 0, sizeof(parser));
    parser.filename = filename;
    parser.file = file;
    return _bfparse(&parser, NULL);
}


static int bfexec(struct bfstate *state, struct bfop *op){
    int depth = 0;
    while(op){
        if(state->verbose){
            fprint_tabs(stderr, depth);
            fprintf(stderr, "pos=%i val=%i ",
                state->pos, state->mem[state->pos]);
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
                    fprintf(stderr, ": output -> ");
                    char out_c = state->mem[state->pos];
                    if(isgraph(out_c)){
                        fprintf(stderr, "'%c'\n", out_c);
                    }else{
                        fprintf(stderr, "%i\n", out_c);
                    }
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

    struct bfop *op = bfparse(filename, file);
    if(!op)return EXIT_FAILURE;

    if(dump){
        bfop_dumpall(op, stderr);
        return EXIT_SUCCESS;
    }else{
        struct bfstate state;
        if(bfstate_init(&state, stdin, stdout))return EXIT_FAILURE;
        state.verbose = verbose;
        if(bfexec(&state, op))return EXIT_FAILURE;
        return EXIT_SUCCESS;
    }
}
