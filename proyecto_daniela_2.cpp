#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <ctype.h>
#include <time.h>
#include <errno.h>
#include <getopt.h>

#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif

#ifndef M_E
#define M_E 2.71828182845904523536
#endif

#define MAX_EXPR_LEN 256
#define MAX_HISTORY 100
#define MAX_FUNC_NAME 16
#define SCICALC_VERSION "1.0"

typedef enum {
    TOKEN_NUMBER,
    TOKEN_OPERATOR,
    TOKEN_FUNCTION,
    TOKEN_LPAREN,
    TOKEN_RPAREN,
    TOKEN_EOF,
    TOKEN_ERROR
} TokenType;

typedef struct {
    TokenType type;
    double value;
    char op;
    char func[MAX_FUNC_NAME];
} Token;

typedef struct {
    char expression[MAX_EXPR_LEN];
    double result;
    time_t timestamp;
} HistoryEntry;

typedef enum {
    CALC_OK,
    CALC_DIVISION_BY_ZERO,
    CALC_DOMAIN_ERROR,
    CALC_RANGE_ERROR,
    CALC_SYNTAX_ERROR
} CalcError;

static const char* expr;
static int pos;
static CalcError last_error = CALC_OK;

static HistoryEntry history[MAX_HISTORY];
static int history_count = 0;

double factorial(double n) {
    if (n < 0 || n != floor(n)) {
        last_error = CALC_DOMAIN_ERROR;
        return NAN;
    }

    if (n <= 1) return 1.0;

    if (n > 170) {
        last_error = CALC_RANGE_ERROR;
        return INFINITY;
    }

    double result = 1.0;
    for (int i = 2; i <= (int)n; i++) {
        result *= i;
    }

    return result;
}

double apply_function(const char* func_name, double arg) {
    last_error = CALC_OK;

    if (strcmp(func_name, "sin") == 0) return sin(arg);
    if (strcmp(func_name, "cos") == 0) return cos(arg);
    if (strcmp(func_name, "tan") == 0) return tan(arg);

    if (strcmp(func_name, "asin") == 0) {
        if (arg < -1.0 || arg > 1.0) {
            last_error = CALC_DOMAIN_ERROR;
            return NAN;
        }
        return asin(arg);
    }

    if (strcmp(func_name, "acos") == 0) {
        if (arg < -1.0 || arg > 1.0) {
            last_error = CALC_DOMAIN_ERROR;
            return NAN;
        }
        return acos(arg);
    }

    if (strcmp(func_name, "atan") == 0) return atan(arg);

    if (strcmp(func_name, "sinh") == 0) return sinh(arg);
    if (strcmp(func_name, "cosh") == 0) return cosh(arg);
    if (strcmp(func_name, "tanh") == 0) return tanh(arg);

    if (strcmp(func_name, "log") == 0 || strcmp(func_name, "ln") == 0) {
        if (arg <= 0) {
            last_error = CALC_DOMAIN_ERROR;
            return NAN;
        }
        return log(arg);
    }

    if (strcmp(func_name, "log10") == 0) {
        if (arg <= 0) {
            last_error = CALC_DOMAIN_ERROR;
            return NAN;
        }
        return log10(arg);
    }

    if (strcmp(func_name, "log2") == 0) {
        if (arg <= 0) {
            last_error = CALC_DOMAIN_ERROR;
            return NAN;
        }
        return log2(arg);
    }

    if (strcmp(func_name, "exp") == 0) return exp(arg);

    if (strcmp(func_name, "sqrt") == 0) {
        if (arg < 0) {
            last_error = CALC_DOMAIN_ERROR;
            return NAN;
        }
        return sqrt(arg);
    }

    if (strcmp(func_name, "cbrt") == 0) return cbrt(arg);

    if (strcmp(func_name, "abs") == 0) return fabs(arg);
    if (strcmp(func_name, "floor") == 0) return floor(arg);
    if (strcmp(func_name, "ceil") == 0) return ceil(arg);
    if (strcmp(func_name, "round") == 0) return round(arg);

    if (strcmp(func_name, "fact") == 0) return factorial(arg);

    last_error = CALC_SYNTAX_ERROR;
    return NAN;
}

const char* get_error_message(CalcError error) {
    switch (error) {
        case CALC_OK: return "Sin errores";
        case CALC_DIVISION_BY_ZERO: return "Division por cero";
        case CALC_DOMAIN_ERROR: return "Argumento fuera del dominio de la funcion";
        case CALC_RANGE_ERROR: return "Resultado fuera del rango representable";
        case CALC_SYNTAX_ERROR: return "Error de sintaxis en la expresion";
        default: return "Error desconocido";
    }
}

static void skip_spaces(void) {
    while (isspace((unsigned char)expr[pos])) pos++;
}

static Token get_next_token(void) {
    Token token;
    token.type = TOKEN_ERROR;
    token.value = 0;
    token.op = 0;
    token.func[0] = '\0';

    skip_spaces();

    if (expr[pos] == '\0') {
        token.type = TOKEN_EOF;
        return token;
    }

    if (isdigit((unsigned char)expr[pos]) || expr[pos] == '.') {
        token.type = TOKEN_NUMBER;
        char* end;
        token.value = strtod(&expr[pos], &end);
        pos = (int)(end - expr);
        return token;
    }

    if (strncmp(&expr[pos], "pi", 2) == 0 && !isalnum((unsigned char)expr[pos + 2])) {
        token.type = TOKEN_NUMBER;
        token.value = M_PI;
        pos += 2;
        return token;
    }

    if (expr[pos] == 'e' && !isalpha((unsigned char)expr[pos + 1])) {
        token.type = TOKEN_NUMBER;
        token.value = M_E;
        pos++;
        return token;
    }

    if (isalpha((unsigned char)expr[pos])) {
        int start = pos;
        while (isalnum((unsigned char)expr[pos]) || expr[pos] == '_') pos++;
        int len = pos - start;
        if (len >= MAX_FUNC_NAME) len = MAX_FUNC_NAME - 1;
        token.type = TOKEN_FUNCTION;
        strncpy(token.func, &expr[start], len);
        token.func[len] = '\0';
        return token;
    }

    switch (expr[pos]) {
        case '+': case '-': case '*': case '/': case '^': case '%':
            token.type = TOKEN_OPERATOR;
            token.op = expr[pos++];
            break;
        case '(':
            token.type = TOKEN_LPAREN;
            pos++;
            break;
        case ')':
            token.type = TOKEN_RPAREN;
            pos++;
            break;
        default:
            pos++;
            break;
    }

    return token;
}

static double parse_expression(void);

static double parse_factor(void) {
    Token token = get_next_token();

    if (token.type == TOKEN_NUMBER) return token.value;

    if (token.type == TOKEN_OPERATOR && token.op == '-') return -parse_factor();
    if (token.type == TOKEN_OPERATOR && token.op == '+') return parse_factor();

    if (token.type == TOKEN_FUNCTION) {
        skip_spaces();
        if (expr[pos] == '(') pos++;
        double val = parse_expression();
        skip_spaces();
        if (expr[pos] == ')') pos++;
        return apply_function(token.func, val);
    }

    if (token.type == TOKEN_LPAREN) {
        double val = parse_expression();
        skip_spaces();
        if (expr[pos] == ')') pos++;
        return val;
    }

    last_error = CALC_SYNTAX_ERROR;
    return NAN;
}

static double parse_power(void) {
    double left = parse_factor();

    skip_spaces();
    int save_pos = pos;
    Token t = get_next_token();

    if (t.type == TOKEN_OPERATOR && t.op == '^') {
        double right = parse_power();
        return pow(left, right);
    } else {
        pos = save_pos;
        return left;
    }
}

static double parse_term(void) {
    double result = parse_power();

    while (1) {
        skip_spaces();
        int save_pos = pos;
        Token t = get_next_token();

        if (t.type == TOKEN_OPERATOR && (t.op == '*' || t.op == '/' || t.op == '%')) {
            double right = parse_power();

            if (t.op == '*') {
                result *= right;
            } else if (t.op == '/') {
                if (right == 0) {
                    last_error = CALC_DIVISION_BY_ZERO;
                    return NAN;
                }
                result /= right;
            } else if (t.op == '%') {
                if (right == 0) {
                    last_error = CALC_DIVISION_BY_ZERO;
                    return NAN;
                }
                result = fmod(result, right);
            }
        } else {
            pos = save_pos;
            break;
        }
    }

    return result;
}

static double parse_expression(void) {
    double result = parse_term();

    while (1) {
        skip_spaces();
        int save_pos = pos;
        Token t = get_next_token();

        if (t.type == TOKEN_OPERATOR && (t.op == '+' || t.op == '-')) {
            double right = parse_term();
            if (t.op == '+') result += right;
            else result -= right;
        } else {
            pos = save_pos;
            break;
        }
    }

    return result;
}

double evaluate_expression(const char* expression) {
    expr = expression;
    pos = 0;
    last_error = CALC_OK;

    double result = parse_expression();

    skip_spaces();
    if (expr[pos] != '\0') {
        last_error = CALC_SYNTAX_ERROR;
        return NAN;
    }

    return result;
}

void add_to_history(const char* expression, double result) {
    if (history_count >= MAX_HISTORY) {
        for (int i = 0; i < MAX_HISTORY - 1; i++) {
            history[i] = history[i + 1];
        }
        history_count = MAX_HISTORY - 1;
    }

    strncpy(history[history_count].expression, expression, MAX_EXPR_LEN - 1);
    history[history_count].expression[MAX_EXPR_LEN - 1] = '\0';
    history[history_count].result = result;
    history[history_count].timestamp = time(NULL);
    history_count++;
}

void show_history(void) {
    if (history_count == 0) {
        printf("Historial vacio\n");
        return;
    }

    printf("HISTORIAL DE CALCULOS\n");
    for (int i = 0; i < history_count; i++) {
        struct tm* tm_info = localtime(&history[i].timestamp);
        printf("[%02d:%02d:%02d] %s = %.10g\n",
               tm_info->tm_hour, tm_info->tm_min, tm_info->tm_sec,
               history[i].expression,
               history[i].result);
    }
}

void clear_history(void) {
    history_count = 0;
    printf("Historial borrado completamente\n");
}

void print_banner(void) {
    printf("\n");
    printf("SciCalc v%s - Calculadora Cientifica para GNU/Linux\n", SCICALC_VERSION);
    printf("Funciones cientificas, historial y modo interactivo\n");
    printf("Comandos: help, history, clear, quit\n\n");
}

void print_help(void) {
    printf("SCICALC - AYUDA RAPIDA\n\n");

    printf("OPERADORES BASICOS:\n");
    printf("   +  -  *  /  ^  %%\n\n");

    printf("FUNCIONES:\n");
    printf("   sin, cos, tan, asin, acos, atan\n");
    printf("   sinh, cosh, tanh\n");
    printf("   log, ln, log10, log2\n");
    printf("   exp, sqrt, cbrt\n");
    printf("   abs, floor, ceil, round\n");
    printf("   fact\n\n");

    printf("CONSTANTES:\n");
    printf("   pi, e\n\n");

    printf("COMANDOS:\n");
    printf("   help      Mostrar esta ayuda\n");
    printf("   history   Ver historial de calculos\n");
    printf("   clear     Borrar historial\n");
    printf("   quit      Salir\n\n");

    printf("EJEMPLOS:\n");
    printf("   2 + 3 * 4\n");
    printf("   sin(pi/2)\n");
    printf("   sqrt(16) + fact(4)\n");
    printf("   log(exp(5))\n\n");
}

/* Dibuja una "calculadora" en pantalla en modo texto */
void draw_calculator(const char* current_input, int has_last, double last_result) {
    /* Limpiar pantalla (Linux). Si algun dia lo usas en Windows, cambia a cls */
    system("clear");

    printf("+------------------------------+\n");
    printf("|        CALCU DANI            |\n");
    printf("+------------------------------+\n");
    if (has_last) {
        printf("| Ultimo: %-20.10g |\n", last_result);
    } else {
        printf("| Ultimo: (ninguno)           |\n");
    }
    printf("| Expr : %-20s |\n", current_input);
    printf("+------------------------------+\n");
    printf("|  7  |  8  |  9  |   /   |\n");
    printf("|  4  |  5  |  6  |   *   |\n");
    printf("|  1  |  2  |  3  |   -   |\n");
    printf("|  0  |  .  |  =  |   +   |\n");
    printf("+------------------------------+\n");
    printf("Escribe una expresion y presiona Enter.\n");
    printf("Comandos: help, history, clear, quit\n\n");
}

/* Modo interactivo con interfaz tipo calculadora */
void interactive_mode(void) {
    char input[MAX_EXPR_LEN];
    double last_result = 0.0;
    int has_last = 0;

    while (1) {
        input[0] = '\0';
        draw_calculator(input, has_last, last_result);

        printf("calc> ");
        fflush(stdout);

        if (!fgets(input, sizeof(input), stdin)) {
            printf("\nHasta luego.\n");
            break;
        }

        input[strcspn(input, "\n")] = 0;

        if (strlen(input) == 0) {
            continue;
        }

        if (strcmp(input, "quit") == 0 || strcmp(input, "exit") == 0) {
            printf("Hasta luego.\n");
            break;
        }

        if (strcmp(input, "help") == 0) {
            print_help();
            printf("\nPresiona Enter para continuar...");
            fgets(input, sizeof(input), stdin);
            continue;
        }

        if (strcmp(input, "history") == 0) {
            show_history();
            printf("\nPresiona Enter para continuar...");
            fgets(input, sizeof(input), stdin);
            continue;
        }

        if (strcmp(input, "clear") == 0) {
            clear_history();
            printf("\nPresiona Enter para continuar...");
            fgets(input, sizeof(input), stdin);
            continue;
        }

        double result = evaluate_expression(input);

        if (isnan(result)) {
            printf("Error: %s\n", get_error_message(last_error));
        } else if (isinf(result)) {
            if (result > 0) {
                printf("Resultado: +infinito\n");
            } else {
                printf("Resultado: -infinito\n");
            }
            add_to_history(input, result);
            has_last = 1;
            last_result = result;
        } else {
            printf("= %.10g\n", result);
            add_to_history(input, result);
            has_last = 1;
            last_result = result;
        }

        printf("\nPresiona Enter para continuar...");
        fgets(input, sizeof(input), stdin);
    }
}

int main(int argc, char* argv[]) {
    print_banner();
    interactive_mode();
    return 0;
}
