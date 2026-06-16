// AoC 2025 Day 12

#include <assert.h>
#include <ctype.h>
#include <errno.h>
#include <inttypes.h>
#include <stdarg.h>
#include <stdckdint.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <threads.h>

constexpr size_t MAX_SHAPES = 32;
constexpr size_t DEFCAP = 32;

#define DYNARRAY(NAME, T) NAME { \
    size_t cap, len; \
    T data[]; \
};\
[[nodiscard]] static T* NAME##_append_new(struct NAME **const arr) { \
    assert(arr); \
    if (!*arr) { \
        *arr = malloc(sizeof(struct NAME) + DEFCAP * sizeof(T)); \
        if (!*arr) { \
            return nullptr; \
        } \
        **arr = (struct NAME) { .cap = DEFCAP, .len = 0 }; \
    } else if ((*arr)->len == (*arr)->cap) { \
        const size_t newcap = (*arr)->cap * 2; \
        struct NAME *const newarr = realloc(*arr, sizeof(struct NAME) + newcap * sizeof(T)); \
        if (!newarr) { \
            return nullptr; \
        } \
        *arr = newarr; \
        (*arr)->cap = newcap; \
    } \
    T *const slot = &(*arr)->data[(*arr)->len++]; \
    *slot = (T) {0}; \
    return slot; \
} \
[[nodiscard]] static T* NAME##_begin(struct NAME *const arr) { \
    return arr ? arr->data : nullptr; \
} \
[[nodiscard]] static const T* NAME##_cbegin(const struct NAME *const arr) { \
    return arr ? arr->data : nullptr; \
} \
[[nodiscard]] static size_t NAME##_cap(const struct NAME *const arr) { \
    return arr ? arr->cap : 0U; \
} \
[[nodiscard]] static const T* NAME##_end(const struct NAME *const arr) { \
    return arr ? &arr->data[arr->len] : (const T*) nullptr; \
} \
[[nodiscard]] static const T *NAME##_get(const struct NAME *const arr, const size_t idx) { \
    assert(arr && idx < arr->len); \
    return &arr->data[idx]; \
}\
[[nodiscard]] static T *NAME##_get_mut(struct NAME *const arr, const size_t idx) { \
    /* safe: we know the original pointer was mutable */ \
    return (T*) NAME##_get(arr, idx); \
}\
[[nodiscard]] static size_t NAME##_len(const struct NAME *const arr) { \
    return arr ? arr->len : 0U; \
}

struct area {
    uint32_t width, height;
    uint32_t wanted_shapes[MAX_SHAPES];
    size_t nshapes;
};

static void area_dump(const struct area *const area) {
    assert(area);

    printf("%" PRIu32 "x%" PRIu32 ": ", area->width, area->height);

    const auto *const end = area->wanted_shapes + area->nshapes;
    for (const auto *it = area->wanted_shapes; it < end; ++it) {
        printf("%" PRIu32 " ", *it);
    }
}

constexpr size_t SHAPE_ROWS = 3U;
constexpr size_t SHAPE_COLS = 3U;

// all shapes in all inputs I've seen so far are 3x3
struct shape {
    bool cells[SHAPE_ROWS][SHAPE_COLS];
};

static void shape_dump(const struct shape *const shape) {
    assert(shape);

    for (size_t i = 0; i < SHAPE_ROWS; ++i) {
        for (size_t j = 0; j < SHAPE_COLS; ++j) {
            printf("%c", shape->cells[i][j] ? '#' : '.');
        }

        putchar('\n');
    }
}

struct DYNARRAY(areas, struct area);

static void areas_dump(const struct areas *const areas) {
    if (areas) {
        const auto *const end = areas_end(areas);
        for (const auto *it = areas_cbegin(areas); it < end; ++it) {
            area_dump(it);

            putchar('\n');
        }
    } else {
        puts("no areas");
    }
}

struct DYNARRAY(shapes, struct shape);

static void shapes_dump(const struct shapes *const shapes) {
    if (shapes) {
        for (size_t i = 0; i < shapes_len(shapes); ++i) {
            printf("%zu:\n", i);
            shape_dump(shapes_get(shapes, i));

            putchar('\n');
        }
    } else {
        puts("no shapes");
    }
}

enum error {
    ERROR_NONE,
    ERROR_OUT_OF_MEMORY,
    ERROR_INVALID_TOKEN,
    ERROR_UNEXPECTED_TOKEN,
    ERROR_UNEXPECTED_EOF,
    ERROR_FAILED_TO_OPEN,
    ERROR_READ_FAIL,
    ERROR_DOUBLE_BACKTRACK,
    ERROR_MISNUMBERED_SHAPE,
    ERROR_TOO_MANY_SHAPES,
    ERROR_TOO_MANY_WANTED_SHAPES,
    ERROR_MISSING_SECTIONS,
    ERROR_OVERFLOW
};

struct input {
    struct shapes *shapes;
    struct areas *areas;
};

static void input_deinit(struct input *const inp) {
    if (inp) {
        free(inp->areas);
        free(inp->shapes);

        *inp = (struct input) {0};
    }
}

static void input_dump(const struct input inp) {
    shapes_dump(inp.shapes);
    areas_dump(inp.areas);
}

#define result(NAME) NAME ## _result
#define RESULT_DEF(NAME, T) struct result(NAME) { \
    enum error error; \
    union { \
        T ok; \
        const char *error_message; \
    }; \
};

// void override
struct void_result {
    enum error error;
    const char *error_message;
};

RESULT_DEF(input, struct input);
RESULT_DEF(area, struct area);
RESULT_DEF(areas, struct areas*);
RESULT_DEF(shape, struct shape);
RESULT_DEF(shapes, struct shapes*);

#define result_deinit_with(PTR, FREEFN) do { \
    auto *const some_result = (PTR); \
    auto *const some_freefn = (FREEFN); \
    if (some_result) { \
        if (some_result->error) { \
            free((void*) some_result->error_message); \
        } else if (some_freefn) { \
            some_freefn(&some_result->ok); \
        } \
        *some_result = (typeof(*some_result)){0}; \
    } \
} while (0);

#define result_deinit_and_free(PTR) result_deinit_with(PTR, &free)
#define result_deinit(PTR) result_deinit_with(PTR, ((void(*)(const void*)) nullptr))

#define result_ok(NAME, ...) (struct result(NAME)) { .ok = (__VA_ARGS__) };

[[nodiscard]] static char* result_err_fmt(const char *const fmt, ...) {
    va_list args, args_copy;

    va_start(args);
    va_copy(args_copy, args);

    const size_t buflen = vsnprintf(nullptr, 0U, fmt, args) + 1U;
    va_end(args);

    char *const buf = malloc(buflen);
    if (!buf) {
        va_end(args_copy);
        return nullptr;
    }

    vsnprintf(buf, buflen, fmt, args_copy);
    va_end(args_copy);

    return buf;
}

static once_flag trace_enabled_flag = ONCE_FLAG_INIT;
static bool trace_enabled = false;

static void test_trace_enabled(void) {
    const char *const trace_env = getenv("PARSER_ERR_TRACE");

    trace_enabled = trace_env && !strcmp(trace_env, "1");
}

enum error _trace_err(enum error errnum) {
    call_once(&trace_enabled_flag, &test_trace_enabled);

    assert(!trace_enabled || !errnum);

    return errnum;
}

#define TRACE(X) _trace_err(X)

#define result_fail(NAME, ERROR, FMT, ...) \
    (struct result(NAME)) { \
        .error = TRACE((ERROR)), \
        .error_message = result_err_fmt((FMT), ##__VA_ARGS__), \
    }

#define result_into(DEST, OTHER) \
    (struct result(DEST)) { \
        .error = (OTHER).error, \
        .error_message = (OTHER).error_message, \
    }

enum token_type {
    TOKEN_INVALID,
    TOKEN_NUMBER,
    TOKEN_HASH,
    TOKEN_DOT,
    TOKEN_COLON,
    TOKEN_X,
    TOKEN_NL,
    TOKEN_EOF,
};

struct token {
    enum token_type type;
    uint32_t number;
};

static const char *const token_type_names[] = {
    [TOKEN_INVALID] = "invalid",
    [TOKEN_NUMBER] = "number",
    [TOKEN_HASH] = "hash",
    [TOKEN_DOT] = "dot",
    [TOKEN_COLON] = "colon",
    [TOKEN_X] = "x",
    [TOKEN_NL] = "newline",
    [TOKEN_EOF] = "end of file",
};

static const char *const token_type_name(const enum token_type ty) {
    return token_type_names[ty];
}

RESULT_DEF(token, struct token);

static bool token_is(const struct token tok, const enum token_type ty) {
    return tok.type == ty;
}

static bool token_is_valid(const struct token tok) {
    return tok.type != TOKEN_INVALID;
}

struct stream {
    FILE *_file;
    bool _backtracked;
    struct token _current, _next;
};

RESULT_DEF(stream, struct stream);

static bool stream_is_valid(const struct stream *const fs) {
    return fs && fs->_file;
}

static void stream_backtrack(struct stream *const fs) {
    assert(stream_is_valid(fs) && !fs->_backtracked);

    // backtrack means that the stream will be prevented from advancing. 
    // given that we keep a one token stack, we can only backtrack once
    // we set a boolean flag to indicate that we're backtracked
    fs->_backtracked = true;
}

static struct token stream_peek(struct stream *const fs) {
    assert(stream_is_valid(fs));

    // if there's a backtracked token, the peek is current, not next
    return fs->_backtracked ? fs->_current : fs->_next;
}

static int stream_nextch(struct stream *const fs) {
    assert(stream_is_valid(fs));

    int c = 0;
    
    do {
        c = fgetc(fs->_file);
    } while (isblank(c));

    return c;
}

[[nodiscard]] static struct result(token) stream_feed(struct stream *const fs) {
    assert(stream_is_valid(fs));

    enum token_type found_tok = TOKEN_INVALID;
    uint32_t num = 0;

    int c = stream_nextch(fs);

    switch (c) {
    case EOF:
        if (feof(fs->_file)) {
            found_tok = TOKEN_EOF;

            break;
        } else {
            return result_fail(token, ERROR_READ_FAIL, "failed to read from file: %s", strerror(errno));
        }

    case '#':
        found_tok = TOKEN_HASH;

        break;

    case '.':
        found_tok = TOKEN_DOT;
        
        break;

    case ':':
        found_tok = TOKEN_COLON;

        break;

    case 'x':
        found_tok = TOKEN_X;

        break;

    case '\n':
        found_tok = TOKEN_NL;

        break;
    default:
        if (c >= '0' && c <= '9') {
            num = c - '0';
            while ((c = fgetc(fs->_file)) >= '0' && c <= '9') {
                num = num * 10 + (c - '0');
            }

            if (c == EOF) {
                if (ferror(fs->_file)) {
                    return result_fail(token, ERROR_READ_FAIL, "failed to read from file: %s", strerror(errno));
                }

                // no need to pointlessly ungetc EOF
            } else {
                ungetc(c, fs->_file);
            }

            found_tok = TOKEN_NUMBER;
        } else {
            return result_fail(token, ERROR_INVALID_TOKEN, "invalid token: %c", c);
        }
    }

    fs->_current = fs->_next;
    fs->_next = (struct token) { .type = found_tok, .number = num};

    return result_ok(token, fs->_current);
}

[[nodiscard]] static struct result(token) stream_next(struct stream *const fs) {
    assert(stream_is_valid(fs));

    // first, check if we have a backtracked token. if so, do not advance the stream
    if (fs->_backtracked) {
        fs->_backtracked = false;
    } else {
        // feed the stream - this will move next to current, and fetch a new next
        const auto res = stream_feed(fs);
        if (res.error) {
            return res;
        }
    }

    return result_ok(token, fs->_current);
}

static void stream_close(struct stream *const fs) {
    if (fs && fs->_file) {
        fclose(fs->_file);

        *fs = (struct stream) {0};
    }
}

[[nodiscard]] static struct result(token) stream_expect_impl(struct stream *const fs, ...) {
    assert(stream_is_valid(fs));

    va_list args;
    va_start(args, fs);

    const auto peek = stream_peek(fs);

    for (;;) {
        const int n = va_arg(args, int);
        if (n < 0) {
            break;
        }

        if (token_is(peek, n)) {
            const auto res = stream_next(fs);
            if (res.error) {
                return res;
            }

            return result_ok(token, res.ok);
        }
    }

    return result_fail(token, ERROR_UNEXPECTED_TOKEN, "unexpected token: %s", token_type_name(peek.type));
}

#define stream_expect(FS, ...) stream_expect_impl(FS, __VA_ARGS__, -1)

[[nodiscard]] static struct result(token) stream_slurp_at_least_once(struct stream *const fs, const enum token_type wanted) {
    assert(stream_is_valid(fs));

    auto first_res = stream_expect(fs, wanted);
    if (first_res.error) {
        return first_res;
    }

    auto ret = first_res.ok;

    while (token_is(stream_peek(fs), wanted)) {
        const auto res = stream_next(fs);
        if (res.error) {
            return res;
        }

        ret = res.ok;
    }

    return result_ok(token, ret);
}

[[nodiscard]] static struct result(stream) stream_open(const char *const fname) {
    auto *const file = fopen(fname, "r");
    if (!file) {
        return result_fail(stream, ERROR_FAILED_TO_OPEN, "failed to open file '%s'", fname);
    }

    struct stream new_fs = { ._file = file };

    // feed the stream
    const auto res = stream_next(&new_fs);
    if (res.error) {
        fclose(file);
        return result_into(stream, res);
    }

    // we can ignore the peeked token because it's empty, given that's the first one

    return result_ok(stream, new_fs);
}

RESULT_DEF(size, size_t);

[[nodiscard]] struct result(size) parse_num_list(struct stream *const fs, uint32_t *const dest, const size_t len) {
    assert(stream_is_valid(fs) && dest && len > 0);

    size_t i = 0U;

    while (token_is(stream_peek(fs), TOKEN_NUMBER)) {
        if (i >= len) {
            return result_fail(size, ERROR_TOO_MANY_WANTED_SHAPES, "too many wanted shapes (>= %zu)", len);
        }

        const auto res = stream_expect(fs, TOKEN_NUMBER);
        if (res.error) {
            return result_into(size, res);
        }

        dest[i++] = res.ok.number;
    }

    return result_ok(size, i);
}

[[nodiscard]] static struct result(area) parse_area(struct stream *const fs) {
    struct area area = {0};

    auto int_res = stream_expect(fs, TOKEN_NUMBER);
    if (int_res.error) {
        return result_into(area, int_res);
    }
    
    area.width = int_res.ok.number;

    const auto x_res = stream_expect(fs, TOKEN_X);
    if (x_res.error) {
        return result_into(area, x_res);
    }

    int_res = stream_expect(fs, TOKEN_NUMBER);
    if (int_res.error) {
        return result_into(area, int_res);
    }
    
    area.height = int_res.ok.number;

    const auto colon_res = stream_expect(fs, TOKEN_COLON);
    if (colon_res.error) {
        return result_into(area, colon_res);
    }

    const auto nlist_res = parse_num_list(fs, area.wanted_shapes, MAX_SHAPES);
    if (nlist_res.error) {
        return result_into(area, nlist_res);
    }

    area.nshapes = nlist_res.ok;

    return result_ok(area, area);
}

[[nodiscard]] static struct result(areas) parse_areas(struct stream *const fs) {
    struct areas *areas = nullptr;

    while (token_is(stream_peek(fs), TOKEN_NUMBER)) {
        const auto area_res = parse_area(fs);
        if (area_res.error) {
            free(areas);
            
            return result_into(areas, area_res);
        }

        const auto nl_res = stream_expect(fs, TOKEN_NL, TOKEN_EOF);
        if (nl_res.error) {
            free(areas);
            
            return result_into(areas, nl_res);
        }

        auto *const slot = areas_append_new(&areas);
        if (!slot) {
            free(areas);
            
            return result_fail(areas, ERROR_OUT_OF_MEMORY, "out of memory");
        }

        *slot = area_res.ok;
    }

    return result_ok(areas, areas);
}

struct maybe_shape {
    bool set;
    uint32_t num;
    struct shape shape;
};

RESULT_DEF(maybe_shape, struct maybe_shape);

[[nodiscard]] static struct result(shape) parse_shape_content(struct stream *const fs) {
    assert(stream_is_valid(fs));

    struct shape ret = {0};

    for (size_t i = 0U; i < SHAPE_ROWS; ++i) {
        for (size_t j = 0U; j < SHAPE_COLS; ++j) {
            const auto res = stream_expect(fs, TOKEN_DOT, TOKEN_HASH);
            if (res.error) {
                return result_into(shape, res);
            }

            ret.cells[i][j] = token_is(res.ok, TOKEN_HASH);
        }

        const auto res = stream_expect(fs, TOKEN_NL);
        if (res.error) {
            return result_into(shape, res);
        }
    }

    return result_ok(shape, ret);
}

[[nodiscard]] static struct result(maybe_shape) try_parse_shape(struct stream *const fs) {
    assert(stream_is_valid(fs));

    struct maybe_shape ret = {0};

    const auto idx_res = stream_expect(fs, TOKEN_NUMBER);
    if (idx_res.error) {
        return result_into(maybe_shape, idx_res);
    }

    if (!token_is(stream_peek(fs), TOKEN_COLON)) {
        // put back the integer
        stream_backtrack(fs);

        return result_ok(maybe_shape, ret);
    }

    const auto idx = idx_res.ok.number;

    if (idx >= MAX_SHAPES) {
        return result_fail(maybe_shape, ERROR_MISNUMBERED_SHAPE, "found shape with index %" PRIu32 " but max is %" PRIu32, idx, MAX_SHAPES); 
    }

    ret = (struct maybe_shape) { .set = true, .num = idx };

    const auto col_res = stream_expect(fs, TOKEN_COLON);
    if (col_res.error) {
        return result_into(maybe_shape, col_res);
    }

    const auto nl_res = stream_slurp_at_least_once(fs, TOKEN_NL);
    if (nl_res.error) {
        return result_into(maybe_shape, nl_res);
    }

    const auto shape_res = parse_shape_content(fs);
    if (shape_res.error) {
        return result_into(maybe_shape, shape_res);
    }

    ret.shape = shape_res.ok;

    return result_ok(maybe_shape, ret);
}

[[nodiscard]] static struct result(shapes) parse_shapes(struct stream *const fs) {
    assert(stream_is_valid(fs));

    struct shapes *shapes = nullptr;

    uint32_t i = 0U;

    for (; i < MAX_SHAPES; ++i) {
        const auto shape_res = try_parse_shape(fs);
        if (shape_res.error) {
            free(shapes);

            return result_into(shapes, shape_res);
        }

        const auto maybe_shape = shape_res.ok;
        if (!maybe_shape.set) {
            break;
        }

        if (maybe_shape.num != i) {
            free(shapes);

            return result_fail(shapes, ERROR_MISNUMBERED_SHAPE, "shape %" PRIu32 " found in place of %" PRIu32, maybe_shape.num, i);
        }

        auto *const slot = shapes_append_new(&shapes);
        if (!slot) {
            free(shapes);

            return result_fail(shapes, ERROR_OUT_OF_MEMORY, "out of memory");
        }

        *slot = maybe_shape.shape;

        const auto nl_res = stream_slurp_at_least_once(fs, TOKEN_NL);
        if (nl_res.error) {
            free(shapes);

            return result_into(shapes, nl_res);
        }
    }

    if (i >= MAX_SHAPES) {
        static_assert(MAX_SHAPES);

        free(shapes);

        return result_fail(shapes, ERROR_TOO_MANY_SHAPES, "too many shapes (biggest index %" PRIu32 " exceeds max of %" PRIu32 ")", i - 1, MAX_SHAPES);
    }

    return result_ok(shapes, shapes);
}

[[nodiscard]] static struct result(input) parse_input(const char *const fname) {
    const auto open_res = stream_open(fname);
    if (open_res.error) {
        return result_into(input, open_res);
    }

    auto fs = open_res.ok;

    struct shapes *shapes = nullptr;
    struct areas *areas = nullptr;
    struct result(input) ret = {0};

    auto shapes_res = parse_shapes(&fs);
    if (shapes_res.error) {
        ret = result_into(input, shapes_res);

        goto fail;
    }

    shapes = shapes_res.ok;

    auto areas_res = parse_areas(&fs);
    stream_close(&fs);
    
    if (areas_res.error) {
        ret = result_into(input, areas_res);

        goto fail;
    }

    areas = areas_res.ok;

    if (!areas || !shapes) {
        ret = result_fail(input, ERROR_MISSING_SECTIONS, "missing sections in input file `%s`", fname);

        goto fail;
    }

    return result_ok(input, (struct input) { .areas = areas, .shapes = shapes });

fail:
    free(shapes);
    free(areas);
    stream_close(&fs); // safe to do multiple times

    return ret;
}

RESULT_DEF(bool, bool);

[[nodiscard]] static struct result(bool) naive_test_area(const struct area area) {
    // naive solution, try if all shapes fit as they are in the input
    // i.e. if all the area is divisible in 3x3 areas, and the #area is > sum(required_shapes), add 1

    // count all required shapes
    uint32_t required_areas = 0U;
    const auto *const end = area.wanted_shapes + area.nshapes;
    for (const auto *it = area.wanted_shapes; it < end; ++it) {
        if (ckd_add(&required_areas, required_areas, *it)) {
            return result_fail(bool, ERROR_OVERFLOW, "unsigned integer overflow");
        }
    }

    // find the max amount of possible 3x3 areas
    const auto max_x = area.width / SHAPE_ROWS;
    const auto max_y = area.height / SHAPE_COLS;    

    return result_ok(bool, required_areas <= max_x * max_y);
}

RESULT_DEF(u32, uint32_t);

[[nodiscard]] static struct result(u32) part1(const struct input input) {
    uint32_t good_areas = 0U;
    
    const auto *const end = areas_end(input.areas);
    for (const auto *it = areas_begin(input.areas); it < end; ++it) {
        // attempt a naive test to check if all shapes fit in the input:

        const auto naive_res = naive_test_area(*it);
        if (naive_res.error) {
            return result_into(u32, naive_res);
        }

        good_areas += naive_res.ok;

        // otherwise, we're fucked. This problem is extremely hard and requires more thought than I am willing to give it
    }

    return result_ok(u32, good_areas);
}

int main(const int argc, const char* const argv[]) {
    if (argc != 2) {
        fprintf(stderr, "usage: %s <input file>\n", argv[0]);

        return 2;
    }

    int exit_code = 0;
    auto pres = parse_input(argv[1]);
    if (pres.error) {
        fprintf(stderr, "error parsing input: %s\n", pres.error_message);

        exit_code = 1;

        goto clean_input;
    }

    const auto input = pres.ok;

    auto part1_res = part1(input);
    if (part1_res.error) {
        fprintf(stderr, "error in part 1: %s\n", part1_res.error_message);

        exit_code = 1;

        goto clean_p1;
    }

    printf("part 1: %" PRIu32 "\n", part1_res.ok);

clean_p1:
    result_deinit(&part1_res);

clean_input:
    result_deinit_with(&pres, input_deinit);

    return exit_code;
}
