
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>


#define BUFSIZE 2048

enum bfaction {
    BF_ACTION_NONE,
    BF_ACTION_INPUT,
    BF_ACTION_OUTPUT,
    BF_ACTIONS
};

struct bfstate {
    FILE *in;
    FILE *out;
    int mem[BUFSIZE];
    int pos;
};

struct bfop {
    int mov;
    int add;
    unsigned int action:2; /* enum bfaction */
    unsigned int is_tail:1;
    struct bfop *loop;
    struct bfop *next;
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


static void bfop_dump(struct bfop *op, FILE *file){
    int depth = 0;
    while(op){
        fprint_tabs(file, depth);
        fprintf(file, "op: mov=%i add=%i action=%i\n",
            op->mov, op->add, op->action);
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


static struct bfop *bfparse(FILE *file, struct bfop *parent){
    struct bfop op_template; /* copied when building a new one */
    struct bfop op; /* building this one */
    struct bfop *first = NULL; /* will return this one */
    struct bfop *last = NULL; /* end of the chain starting at first */
    struct bfop **next = &first; /* where next in chain will go */
    memset(&op_template, 0, sizeof(op_template));
    op = op_template;
    for(char c; (c = getc(file)) != EOF && c != ']';){
        switch(c){
            case '<':
            case '>':
                if(op.add || op.action){
                    last = bfop_clone(&op);
                    if(!last)goto err;
                    *next = last;
                    next = &last->next;
                    op = op_template;
                }
                if(c == '<')op.mov--;
                else op.mov++;
                break;
            case '-':
            case '+':
                if(op.action){
                    last = bfop_clone(&op);
                    if(!last)goto err;
                    *next = last;
                    next = &last->next;
                    op = op_template;
                }
                if(c == '-')op.add--;
                else op.add++;
                break;
            case ',':
            case '.':
                if(op.action){
                    last = bfop_clone(&op);
                    if(!last)goto err;
                    *next = last;
                    next = &last->next;
                    op = op_template;
                }
                op.action = c == ','? BF_ACTION_INPUT: BF_ACTION_OUTPUT;
                break;
            case '[':
                {
                    last = bfop_clone(&op);
                    if(!last)goto err;
                    *next = last;
                    next = &last->next;
                    op = op_template;

                    struct bfop *loop = bfparse(file, last);
                    if(!loop)goto err;
                    last->loop = loop;
                }
                break;
            default: break;
        }
    }
    {
        /* Even if !(op.mov || op.add || op.action), we make an op,
        so that caller knows they're not getting NULL.
        This doesn't just double as a "secret error return value", it
        also means caller can eval us and get noop behaviour instead
        of NULL deref... */
        last = bfop_clone(&op);
        if(!last)goto err;
        *next = last;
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


static int bfexec(struct bfstate *state, struct bfop *op){
    while(op){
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
                putc(state->mem[state->pos], state->out);
                break;
            default: break;
        }
        if(op->loop && state->mem[state->pos]){
            op = op->loop;
        }else if(op->is_tail){
            if(state->mem[state->pos])op = op->next->loop;
            else op = op->next->next;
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
        "  -h --help   Show this message.\n"
        "  -D --dump   Dump the parsed program.\n"
    );
}


int main(int n_args, char **args){
    if(n_args < 2){
        help();
        return EXIT_FAILURE;
    }
    bool dump = false;
    for(int i = 2; i < n_args; i++){
        char *arg = args[i];
        if(!strcmp(arg, "-h") || !strcmp(arg, "--help")){
            help();
        }else if(!strcmp(arg, "-D") || !strcmp(arg, "--dump")){
            dump = true;
        }
    }

    const char *filename = args[1];
    FILE *file = fopen(filename, "r");
    if(!file){
        fprintf(stderr, "Couldn't open file: %s\n", filename);
        perror("fopen");
        return EXIT_FAILURE;
    }

    struct bfop *op = bfparse(file, NULL);
    if(!op)return EXIT_FAILURE;

    if(dump){
        bfop_dump(op, stderr);
        return EXIT_SUCCESS;
    }else{
        struct bfstate state;
        if(bfstate_init(&state, stdin, stdout))return EXIT_FAILURE;
        if(bfexec(&state, op))return EXIT_FAILURE;
        return EXIT_SUCCESS;
    }
}
