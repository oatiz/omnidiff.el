/* Optional native operations for omnidiff.el.  SPDX-License-Identifier: GPL-3.0-or-later */
#define _POSIX_C_SOURCE 200809L
#include <emacs-module.h>
#include <stdbool.h>
#include <stdint.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include <zlib.h>
#ifdef __APPLE__
#include <CoreGraphics/CoreGraphics.h>
#include <ImageIO/ImageIO.h>
#include <dispatch/dispatch.h>
#endif

int plugin_is_GPL_compatible;
typedef unsigned char byte;
typedef struct {
    byte *p;
    size_t n;
} Bytes;

static bool pending(emacs_env *e) {
    return e->non_local_exit_check(e) != emacs_funcall_exit_return;
}

static emacs_value cons(emacs_env *e, emacs_value a, emacs_value b) {
    return e->funcall(e, e->intern(e, "cons"), 2, (emacs_value[]){a, b});
}

static Bytes copy_string(emacs_env *e, emacs_value value) {
    ptrdiff_t n = 0;
    if (!e->copy_string_contents(e, value, NULL, &n) || n <= 0) return (Bytes){0};
    byte *p = malloc(n);
    if (!p || !e->copy_string_contents(e, value, (char *)p, &n)) {
        free(p);
        return (Bytes){0};
    }
    return (Bytes){p, n - 1};
}

static emacs_value binary(emacs_env *e, Bytes b) {
    return b.p ? e->make_unibyte_string(e, (const char *)b.p, b.n) : e->intern(e, "nil");
}

/* LCS.  UTF-8 bytes alone cannot distinguish a Unicode string from its
   unibyte encoding.  For non-ASCII matches also check Lisp string equality. */
typedef struct {
    Bytes bytes;
    emacs_value value;
    uint64_t hash;
} Word;

static bool same_word(emacs_env *e, const Word *a, const Word *b) {
    if (a->bytes.n != b->bytes.n || memcmp(a->bytes.p, b->bytes.p, a->bytes.n)) return false;
    for (size_t i = 0; i < a->bytes.n; i++) {
        if (a->bytes.p[i] >= 128)
            return e->is_not_nil(
                e, e->funcall(e, e->intern(e, "equal"), 2, (emacs_value[]){a->value, b->value}));
    }
    return true;
}

static bool matching(emacs_env *e, emacs_value a, emacs_value b, bool *ok) {
    if (e->eq(e, a, b)) return true;
    Word x = {copy_string(e, a), a, 0}, y = {copy_string(e, b), b, 0};
    *ok = x.bytes.p && y.bytes.p;
    bool equal = *ok && same_word(e, &x, &y);
    free(x.bytes.p);
    free(y.bytes.p);
    return equal;
}

/* IDs are indices into an open-addressed table, at most half full. */
static bool intern_words(emacs_env *e, emacs_value vec, size_t start, size_t count, Word *table,
                         size_t capacity, uint32_t *ids) {
    for (size_t i = 0; i < count; i++) {
        emacs_value value = e->vec_get(e, vec, start + i);
        Word word = {copy_string(e, value), value, UINT64_C(14695981039346656037)};
        if (!word.bytes.p) return false;
        for (size_t j = 0; j < word.bytes.n; j++) {
            word.hash ^= word.bytes.p[j];
            word.hash *= UINT64_C(1099511628211);
        }
        size_t k = word.hash & (capacity - 1);
        while (table[k].bytes.p && !(word.hash == table[k].hash && same_word(e, &word, &table[k])))
            k = (k + 1) & (capacity - 1);
        if (table[k].bytes.p)
            free(word.bytes.p);
        else
            table[k] = word;
        ids[i] = (uint32_t)k;
    }
    return !pending(e);
}

static emacs_value pair(emacs_env *e, size_t i, size_t j, emacs_value list) {
    return cons(e, cons(e, e->make_integer(e, i), e->make_integer(e, j)), list);
}

static emacs_value lcs(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data) {
    (void)data;
    emacs_value a = args[0], b = args[1], result = e->intern(e, "nil");
    size_t start = 0, end_a = e->vec_size(e, a), end_b = e->vec_size(e, b);
    if (pending(e)) return result;
    bool ok = true;
    while (start < end_a && start < end_b &&
           matching(e, e->vec_get(e, a, start), e->vec_get(e, b, start), &ok))
        start++;
    while (ok && start < end_a && start < end_b &&
           matching(e, e->vec_get(e, a, end_a - 1), e->vec_get(e, b, end_b - 1), &ok)) {
        result = pair(e, --end_a, --end_b, result);
        if (pending(e)) return result;
    }
    size_t n = end_a - start, m = end_b - start, stride = m + 1;
    bool compute = ok && n && m;
    if (compute && argc == 3 && e->is_not_nil(e, args[2])) {
        /* Compare in Lisp so even a bignum MAX-CELLS keeps its exact meaning. */
        if (n > INTMAX_MAX / m) goto fail;
        emacs_value cells = e->make_integer(e, n * m);
        compute =
            e->is_not_nil(e, e->funcall(e, e->intern(e, "<="), 2, (emacs_value[]){cells, args[2]}));
    }
    if (compute) {
        if (n + m > UINT32_MAX / 2 || n + 1 > SIZE_MAX / sizeof(uint32_t) / stride) goto fail;
        size_t capacity = 1;
        while (capacity < (n + m) * 2) capacity *= 2;
        Word *table = calloc(capacity, sizeof *table);
        uint32_t *ids = calloc(n + m, sizeof *ids);
        ok = table && ids && intern_words(e, a, start, n, table, capacity, ids) &&
             intern_words(e, b, start, m, table, capacity, ids + n);
        if (table)
            for (size_t k = 0; k < capacity; k++) free(table[k].bytes.p);
        free(table);
        uint32_t *dp = ok ? calloc((n + 1) * stride, sizeof *dp) : NULL;
        if (!dp) {
            free(ids);
            goto fail;
        }
        for (size_t i = n; i-- > 0;) {
            if (!(i % 128) && e->should_quit(e)) {
                free(dp);
                free(ids);
                e->non_local_exit_signal(e, e->intern(e, "quit"), e->intern(e, "nil"));
                return result;
            }
            uint32_t *row = dp + i * stride, *next = row + stride;
            for (size_t j = m; j-- > 0;)
                row[j] = ids[i] == ids[n + j]    ? next[j + 1] + 1
                         : next[j] >= row[j + 1] ? next[j]
                                                 : row[j + 1];
        }
        /* Reuse consumed IDs to save the forward path, then cons backwards. */
        size_t count = 0;
        for (size_t i = 0, j = 0; i < n && j < m;) {
            if (ids[i] == ids[n + j]) {
                ids[count] = i++;
                ids[n + count] = j++;
                count++;
            } else if (dp[(i + 1) * stride + j] >= dp[i * stride + j + 1])
                i++;
            else
                j++;
        }
        free(dp);
        while (count && !pending(e)) {
            count--;
            result = pair(e, start + ids[count], start + ids[n + count], result);
        }
        free(ids);
    }
    if (!ok) goto fail;
    while (start && !pending(e)) {
        start--;
        result = pair(e, start, start, result);
    }
    return result;
fail:
    if (!pending(e)) e->non_local_exit_signal(e, e->intern(e, "memory-full"), e->intern(e, "nil"));
    return result;
}

/* Images.  The module thread owns Lisp values.  Parallel work only touches
   native buffers, with a barrier between decoding, mask and rendering. */
/* Keep one byte before each RGBA row for PNG's filter tag.  The mask
   pass finishes before rendering reuses these rows in place. */
typedef struct {
    size_t w, h;
    byte *rgba;
} Image;
static const byte signature[] = {137, 80, 78, 71, 13, 10, 26, 10};
static bool dimensions(size_t w, size_t h) {
    return w && h && w <= (64u << 20) / h;
}

static uint32_t be32(const byte *p) {
    return (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3];
}

static int paeth(int a, int b, int c) {
    int da = abs(b - c), db = abs(a - c), dc = abs(a + b - 2 * c);
    return da <= db && da <= dc ? a : db <= dc ? b : c;
}

static bool unfilter(byte *restrict p, const byte *restrict prev, size_t n, size_t channels,
                     int filter) {
    switch (filter) {
    case 0:
        break;
    case 1:
        for (size_t i = channels; i < n; i++) p[i] += p[i - channels];
        break;
    case 2:
        if (prev)
            for (size_t i = 0; i < n; i++) p[i] += prev[i];
        break;
    case 3:
        for (size_t i = 0; i < n; i++)
            p[i] += ((i < channels ? 0 : p[i - channels]) + (prev ? prev[i] : 0)) >> 1;
        break;
    case 4:
        for (size_t i = 0; i < n; i++)
            p[i] += paeth(i < channels ? 0 : p[i - channels], prev ? prev[i] : 0,
                          i < channels || !prev ? 0 : prev[i - channels]);
        break;
    default:
        return false;
    }
    return true;
}

/* Decode the common PNG subset without a premultiplied intermediate. */
static Image png_decode(Bytes input) {
    Image out = {0};
    const byte *p = input.p, *end = p + input.n;
    if (input.n < 33 || be32(p + 8) != 13 || memcmp(p + 12, "IHDR", 4) ||
        crc32(0, p + 12, 17) != be32(p + 29))
        return out;
    size_t w = be32(p + 16), h = be32(p + 20);
    int type = p[25];
    static const byte channels[] = {1, 0, 3, 1, 2, 0, 4};
    if (!dimensions(w, h) || p[24] != 8 || type > 6 || !channels[type] || p[26] || p[27] || p[28])
        return out;
    size_t step = channels[type], stride = 1 + w * step, raw_size = stride * h;
    byte *raw = malloc(raw_size + 1);
    z_stream z = {.next_out = raw, .avail_out = (uInt)(raw_size + 1)};
    if (!raw || inflateInit(&z) != Z_OK) {
        free(raw);
        return out;
    }
    const byte *palette = NULL, *alpha = NULL;
    size_t colors = 0, alphas = 0;
    int status = Z_OK;
    bool done = false;
    for (p += 33; end - p >= 12;) {
        size_t n = be32(p);
        if (n > (size_t)(end - p) - 12 || n > INT_MAX || crc32(0, p + 4, n + 4) != be32(p + 8 + n))
            goto cleanup;
        const byte *name = p + 4, *data = p + 8;
        p += n + 12;
        if (!memcmp(name, "IDAT", 4)) {
            if (!n) continue;
            if (status == Z_STREAM_END) goto cleanup;
            z.next_in = (Bytef *)data;
            z.avail_in = (uInt)n;
            status = inflate(&z, Z_NO_FLUSH);
            if ((status != Z_OK && status != Z_STREAM_END) || z.avail_in) goto cleanup;
        } else if (!memcmp(name, "PLTE", 4)) {
            if (!n || n > 768 || n % 3) goto cleanup;
            palette = data;
            colors = n / 3;
        } else if (!memcmp(name, "tRNS", 4)) {
            if (!((type == 3 && n <= colors) || (type == 0 && n == 2) || (type == 2 && n == 6)))
                goto cleanup;
            alpha = data;
            alphas = n;
        } else if (!memcmp(name, "IEND", 4)) {
            done = !n;
            break;
        } else if (!(name[0] & 32))
            goto cleanup;
    }
    if (!done || status != Z_STREAM_END || z.total_out != raw_size) goto cleanup;
    out.rgba = type == 6 ? raw : malloc((w * 4 + 1) * h);
    if (!out.rgba) goto cleanup;
    for (size_t y = 0; y < h; y++) {
        byte *row = raw + y * stride + 1, *dest = out.rgba + y * (w * 4 + 1) + 1;
        if (!unfilter(row, y ? row - stride : NULL, stride - 1, step, row[-1])) goto cleanup;
        if (type == 6) continue;
        for (size_t x = 0; x < w; x++, dest += 4, row += step) {
            if (type == 3) {
                if (*row >= colors) goto cleanup;
                memcpy(dest, palette + 3 * *row, 3);
                dest[3] = *row < alphas ? alpha[*row] : 255;
            } else if (type == 2) {
                memcpy(dest, row, 3);
                dest[3] = alpha && !alpha[0] && !alpha[2] && !alpha[4] && row[0] == alpha[1] &&
                                  row[1] == alpha[3] && row[2] == alpha[5]
                              ? 0
                              : 255;
            } else {
                dest[0] = dest[1] = dest[2] = row[0];
                dest[3] = type == 4 ? row[1] : alpha && !alpha[0] && row[0] == alpha[1] ? 0 : 255;
            }
        }
    }
    out.w = w;
    out.h = h;
cleanup:
    inflateEnd(&z);
    if (out.rgba != raw) free(raw);
    if (!out.w) {
        free(out.rgba);
        out.rgba = NULL;
    }
    return out;
}

static Image decode(Bytes input) {
    Image out = {0};
    if (input.n < 8 || input.n > INT_MAX) return out;
    if (!memcmp(input.p, signature, 8)) {
        if (input.n < 33 || !dimensions(be32(input.p + 16), be32(input.p + 20))) return out;
        if (input.p[24] == 8 && !input.p[28]) return png_decode(input);
    }
#ifdef __APPLE__
    CFDataRef data = CFDataCreateWithBytesNoCopy(NULL, input.p, input.n, kCFAllocatorNull);
    if (!data) return out;
    CGImageSourceRef source = CGImageSourceCreateWithData(data, NULL);
    CFRelease(data);
    if (!source) return out;
    CGImageRef img = CGImageSourceCreateImageAtIndex(source, 0, NULL);
    CFRelease(source);
    if (!img) return out;
    size_t w = CGImageGetWidth(img), h = CGImageGetHeight(img);
    if (dimensions(w, h)) {
        CGColorSpaceRef space = CGColorSpaceCreateWithName(kCGColorSpaceSRGB);
        byte *rgba = malloc(w * h * 4);
        CGContextRef ctx =
            rgba && space
                ? CGBitmapContextCreate(rgba, w, h, 8, 4 * w, space,
                                        kCGImageAlphaPremultipliedLast | kCGBitmapByteOrder32Big)
                : NULL;
        if (space) CGColorSpaceRelease(space);
        if (ctx) {
            CGContextSetBlendMode(ctx, kCGBlendModeCopy);
            CGContextDrawImage(ctx, CGRectMake(0, 0, w, h), img);
            CGContextRelease(ctx);
            for (size_t i = 0; i < w * h * 4; i += 4) {
                int a = rgba[i + 3];
                if (a && a < 255)
                    for (int k = 0; k < 3; k++) {
                        int c = (rgba[i + k] * 255 + a / 2) / a;
                        rgba[i + k] = c > 255 ? 255 : c;
                    }
            }
            byte *rows = malloc((4 * w + 1) * h);
            if (rows) {
                for (size_t y = 0; y < h; y++)
                    memcpy(rows + y * (4 * w + 1) + 1, rgba + y * 4 * w, 4 * w);
                out = (Image){w, h, rows};
            }
            free(rgba);
        } else
            free(rgba);
    }
    CGImageRelease(img);
#endif
    return out;
}

static void put32(byte *p, uint32_t n) {
    p[0] = n >> 24;
    p[1] = n >> 16;
    p[2] = n >> 8;
    p[3] = n;
}

static byte *chunk(byte *p, const char *type, size_t n) {
    put32(p, n);
    memcpy(p + 4, type, 4);
    put32(p + 8 + n, crc32(0, p + 4, n + 4));
    return p + 12 + n;
}

typedef struct {
    const byte *raw;
    byte *zbody;
    size_t nblocks, total_len;
    uLong adler[8], crc[8];
    size_t slen[8], zlen[8];
} StoredWork;

static void stored_band(void *ctx, size_t band) {
    StoredWork *w = ctx;
    size_t b0 = (band * w->nblocks) / 8, b1 = ((band + 1) * w->nblocks) / 8;
    if (b0 >= b1) return;
    size_t s0 = b0 * 65535;
    size_t s1 = b1 == w->nblocks ? w->total_len : b1 * 65535;
    byte *dst = w->zbody + b0 * 65540;
    byte *d = dst;
    for (size_t b = b0; b < b1; b++) {
        size_t off = b * 65535;
        size_t n = off + 65535 <= w->total_len ? 65535 : w->total_len - off;
        uint16_t u = (uint16_t)n, nu = (uint16_t)~u;
        d[0] = (b + 1 == w->nblocks) ? 1 : 0;
        d[1] = u & 0xff;
        d[2] = u >> 8;
        d[3] = nu & 0xff;
        d[4] = nu >> 8;
        memcpy(d + 5, w->raw + off, n);
        d += 5 + n;
    }
    w->slen[band] = s1 - s0;
    w->zlen[band] = (size_t)(d - dst);
    w->adler[band] = adler32(1, w->raw + s0, (uInt)(s1 - s0));
    w->crc[band] = crc32(0, dst, (uInt)(d - dst));
}

/* Direct zero-intermediate parallel stored-DEFLATE PNG encoder for large images:
   frames 65,535-byte stored blocks directly into IDAT and combines Adler32 + CRC32. */
static Bytes encode(const byte *raw, size_t w, size_t h) {
    size_t len = (w * 4 + 1) * h;
    if (len >= 65536) {
        size_t nblocks = (len + 65534) / 65535;
        size_t zlen = 2 + len + nblocks * 5 + 4;
        byte *png = malloc(57 + zlen);
        if (!png) return (Bytes){0};
        memcpy(png, signature, 8);
        put32(png + 16, w);
        put32(png + 20, h);
        memcpy(png + 24, "\x08\x06\x00\x00\x00", 5);
        byte *p = chunk(png + 8, "IHDR", 13);
        put32(p, (uint32_t)zlen);
        memcpy(p + 4, "IDAT\x78\x01", 6);
        StoredWork sw = {.raw = raw, .zbody = p + 10, .nblocks = nblocks, .total_len = len};
#ifdef __APPLE__
        dispatch_apply_f(8, DISPATCH_APPLY_AUTO, &sw, stored_band);
#else
        for (size_t i = 0; i < 8; i++) stored_band(&sw, i);
#endif
        uLong adl = 1;
        bool first = true;
        uLong crc = crc32(0, p + 4, 6);
        for (size_t i = 0; i < 8; i++) {
            if (!sw.zlen[i]) continue;
            adl = first ? sw.adler[i] : adler32_combine(adl, sw.adler[i], (z_off_t)sw.slen[i]);
            first = false;
            crc = crc32_combine(crc, sw.crc[i], (z_off_t)sw.zlen[i]);
        }
        byte *trl = p + 8 + zlen - 4;
        put32(trl, (uint32_t)adl);
        crc = crc32(crc, trl, 4);
        put32(p + 8 + zlen, (uint32_t)crc);
        p += 12 + zlen;
        p = chunk(p, "IEND", 0);
        return (Bytes){png, (size_t)(p - png)};
    }
    uLongf cap = compressBound(len);
    byte *png = malloc(57 + cap);
    if (!png) return (Bytes){0};
    memcpy(png, signature, 8);
    put32(png + 16, w);
    put32(png + 20, h);
    memcpy(png + 24, "\x08\x06\x00\x00\x00", 5);
    byte *p = chunk(png + 8, "IHDR", 13);
    if (compress2(p + 8, &cap, raw, len, 1) != Z_OK) {
        free(png);
        return (Bytes){0};
    }
    p = chunk(p, "IDAT", cap);
    p = chunk(p, "IEND", 0);
    return (Bytes){png, p - png};
}

typedef struct {
    Bytes input[2], output[2];
    Image image[2];
    byte *mask;
    byte threshold, highlight[3];
    bool dark, sbs, mask_only;
} Comparison;

static void apply(size_t n, bool parallel, Comparison *c, void (*fn)(void *, size_t)) {
#ifdef __APPLE__
    if (parallel) {
        dispatch_apply_f(n, DISPATCH_APPLY_AUTO, c, fn);
        return;
    }
#else
    (void)parallel;
#endif
    for (size_t i = 0; i < n; i++) fn(c, i);
}

static void decode_side(void *ctx, size_t side) {
    Comparison *c = ctx;
    c->image[side] = decode(c->input[side]);
}

static void encode_side(void *ctx, size_t i) {
    Comparison *c = ctx;
    size_t side = c->sbs ? i : 1;
    c->output[side] = encode(c->image[side].rgba, c->image[side].w, c->image[side].h);
}

static void mask_row(void *ctx, size_t y) {
    Comparison *c = ctx;
    size_t w = c->image[0].w;
    /* Zero padding keeps dilation within the image at row boundaries. */
    byte *mask = c->mask + (y + 1) * (w + 2) + 1;
    size_t offset = y * (4 * w + 1) + 1;
    const byte *a = c->image[0].rgba + offset, *b = c->image[1].rgba + offset;
    if (!memcmp(a, b, 4 * w)) return;
    for (size_t x = 0; x < w; x++, a += 4, b += 4) {
        mask[x] = (abs(a[0] - b[0]) > c->threshold) | (abs(a[1] - b[1]) > c->threshold) |
                  (abs(a[2] - b[2]) > c->threshold) | (abs(a[3] - b[3]) > c->threshold);
    }
}

static void over(byte *dst, const byte *src, const byte *rgb, int alpha) {
    int top = alpha * 255, bottom = src[3] * (255 - alpha), sum = top + bottom;
    for (int k = 0; k < 3; k++) dst[k] = (rgb[k] * top + src[k] * bottom + sum / 2) / sum;
    dst[3] = (sum + 127) / 255;
}

static void desaturate(byte *dst, bool dark) {
    double luma = 0.212656 * dst[0] + 0.715158 * dst[1] + 0.072186 * dst[2];
    dst[0] = dst[1] = dst[2] = (byte)(dark ? 0.68 * luma + 8.15 : 0.62 * luma + 87.2);
}

static void render_row(void *ctx, size_t y) {
    Comparison *c = ctx;
    size_t w = c->image[0].w, stride = w + 2;
    const byte *mask = c->mask + (y + 1) * stride + 1;
    static const byte fill[][3] = {{217, 119, 6}, {240, 168, 72}};
    static const byte rim[][3] = {{180, 83, 9}, {245, 190, 107}};
    static const byte low[][3] = {{246, 247, 250}, {20, 22, 30}};
    bool dark = c->dark;
    int pct = c->sbs ? 18 : dark ? 24 : 22;
    /* No changed pixel in this row or its neighbors means no contour.
       Zero fuzz also guarantees that the two source rows are identical. */
    if (!c->mask_only && !c->threshold && !memchr(mask - stride - 1, 1, 3 * stride)) {
        size_t bytes = w * 4 + 1;
        byte *row = c->image[1].rgba + y * bytes;
        row[0] = 0;
        for (size_t i = 1; i < bytes; i += 4) desaturate(row + i, dark);
        if (c->sbs) memcpy(c->image[0].rgba + y * bytes, row, bytes);
        return;
    }
    for (int side = !c->sbs; side <= 1; side++) {
        byte *dst = c->image[side].rgba + y * (w * 4 + 1);
        *dst++ = 0;
        for (size_t x = 0; x < w; x++, dst += 4) {
            if (c->mask_only) {
                if (mask[x]) {
                    memcpy(dst, c->highlight, 3);
                    dst[3] = 255;
                } else
                    over(dst, dst, low[dark], dark ? 166 : 184);
            } else if (mask[x]) {
                for (int k = 0; k < 3; k++)
                    dst[k] = (dst[k] * (100 - pct) + fill[dark][k] * pct + 50) / 100;
            } else if (side == 1 && c->sbs && !c->threshold) {
                /* With zero fuzz an unmasked pair is identical, including
                   opacity and contour.  The first side is already rendered. */
                memcpy(dst, c->image[0].rgba + y * (w * 4 + 1) + 1 + x * 4, 4);
            } else {
                desaturate(dst, dark);
                const byte *mid = mask + x, *up = mid - stride, *down = mid + stride;
                if (up[0] | mid[-1] | mid[1] | down[0])
                    over(dst, dst, rim[dark], dark ? 89 : 102);
            }
        }
    }
}

static bool parse_hex(Bytes hex, byte rgb[3]) {
    if (hex.n != 7 || *hex.p != '#') return false;
    for (int i = 0; i < 6; i++) {
        int ch = hex.p[i + 1];
        if (ch >= '0' && ch <= '9')
            ch -= '0';
        else if (ch >= 'a' && ch <= 'f')
            ch -= 'a' - 10;
        else if (ch >= 'A' && ch <= 'F')
            ch -= 'A' - 10;
        else
            return false;
        rgb[i / 2] = (i % 2 ? 16 * rgb[i / 2] : 0) + ch;
    }
    return true;
}

static emacs_value compare_images(emacs_env *e, emacs_value *args, bool mask_only) {
    emacs_value result = e->intern(e, "nil");
    Comparison c = {.mask_only = mask_only, .dark = e->is_not_nil(e, args[mask_only ? 2 : 3])};
    if (mask_only) {
        Bytes hex = copy_string(e, args[3]);
        bool valid = parse_hex(hex, c.highlight);
        free(hex.p);
        if (!valid) return result;
    } else {
        c.sbs = e->eq(e, args[2], e->intern(e, "spotlight-sbs"));
        if (!c.sbs && !e->eq(e, args[2], e->intern(e, "spotlight"))) return result;
    }
    intmax_t fuzz = e->extract_integer(e, args[4]);
    if (pending(e)) return result;
    c.threshold = fuzz <= 0 ? 0 : fuzz >= 100 ? 255 : fuzz * 255 / 100;
    for (int i = 0; i < 2; i++) {
        c.input[i] = copy_string(e, args[i]);
        if (!c.input[i].p) goto cleanup;
    }
    apply(2, true, &c, decode_side);
    size_t w = c.image[0].w, h = c.image[0].h;
    if (!w || w != c.image[1].w || h != c.image[1].h) goto cleanup;
    c.mask = calloc(w + 2, h + 2);
    if (!c.mask) goto cleanup;
    apply(h, w * h >= 65536, &c, mask_row);
    apply(h, w * h >= 65536, &c, render_row);
    apply(c.sbs ? 2 : 1, c.sbs, &c, encode_side);
    if (c.output[1].p && (!c.sbs || c.output[0].p)) {
        result = binary(e, c.output[1]);
        if (c.sbs) result = cons(e, binary(e, c.output[0]), result);
    }
cleanup:
    free(c.mask);
    for (int i = 0; i < 2; i++) {
        free(c.input[i].p);
        free(c.image[i].rgba);
        free(c.output[i].p);
    }
    return result;
}

static emacs_value spotlight(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data) {
    (void)argc;
    (void)data;
    return compare_images(e, args, false);
}

static emacs_value mask(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data) {
    (void)argc;
    (void)data;
    return compare_images(e, args, true);
}

/* Archives.  Never materialize a member name on disk.  Anything outside the
   supported subset goes back to the existing Python reader, including files
   too large for this synchronous in-memory path. */
enum { stream_limit = 256u << 20 };
typedef enum { MISSING, FOUND, TOO_LARGE, UNSUPPORTED } Status;
typedef struct {
    Status status;
    Bytes bytes;
} Member;
#define STATUS(s) ((Member){.status = (s)})

static Member member_copy(Bytes src, size_t limit) {
    if (limit && src.n > limit) return STATUS(TOO_LARGE);
    if (src.n > stream_limit) return STATUS(UNSUPPORTED);
    byte *p = malloc(src.n + 1);
    if (!p) return STATUS(UNSUPPORTED);
    memcpy(p, src.p, src.n);
    return (Member){FOUND, {p, src.n}};
}

static Bytes normalized(Bytes name) {
    while (name.n >= 2 && name.p[0] == '.' && name.p[1] == '/') {
        name.n -= 2;
        name.p += 2;
    }
    while (name.n && name.p[0] == '/') {
        name.n--;
        name.p++;
    }
    return name;
}

static bool same_bytes(Bytes a, Bytes b) {
    return a.n == b.n && !memcmp(a.p, b.p, a.n);
}

static int match_name(Bytes name, Bytes key) {
    return same_bytes(name, key) ? 2 : same_bytes(normalized(name), normalized(key));
}

static unsigned le16(const byte *p) {
    return p[0] | (unsigned)p[1] << 8;
}
static uint32_t le32(const byte *p) {
    return le16(p) | (uint32_t)le16(p + 2) << 16;
}

static bool read_at(FILE *f, size_t offset, byte *out, size_t n) {
    return !fseeko(f, (off_t)offset, SEEK_SET) && fread(out, 1, n, f) == n;
}

static Member zip_read(FILE *f, size_t directory, const byte *entry, size_t limit) {
    size_t size = le32(entry + 24), packed = le32(entry + 20), offset = le32(entry + 42);
    unsigned method = le16(entry + 10);
    if (size == UINT32_MAX || packed == UINT32_MAX || offset == UINT32_MAX || (le16(entry + 8) & 1) ||
        (method != 0 && method != 8))
        return STATUS(UNSUPPORTED);
    if (limit && size > limit) return STATUS(TOO_LARGE);
    if (size > stream_limit || packed > stream_limit) return STATUS(UNSUPPORTED);
    byte header[30];
    if (offset > directory || sizeof header > directory - offset ||
        !read_at(f, offset, header, sizeof header) || memcmp(header, "PK\003\004", 4) ||
        le16(header + 8) != method || (le16(header + 6) & 1) || le32(header + 18) == UINT32_MAX ||
        le32(header + 22) == UINT32_MAX || le16(header + 26) != le16(entry + 28))
        return STATUS(UNSUPPORTED);
    size_t name_size = le16(header + 26);
    offset += sizeof header;
    if (name_size > directory - offset) return STATUS(UNSUPPORTED);
    byte *name = malloc(name_size + 1);
    bool same = name && read_at(f, offset, name, name_size) && !memcmp(name, entry + 46, name_size);
    free(name);
    offset += name_size + le16(header + 28);
    if (!same || offset > directory || packed > directory - offset) return STATUS(UNSUPPORTED);
    byte *src = malloc(packed + 1);
    if (!src || !read_at(f, offset, src, packed)) {
        free(src);
        return STATUS(UNSUPPORTED);
    }
    byte *out = src;
    bool ok = packed == size;
    if (method == 8) {
        out = malloc(size + 1);
        z_stream z = {
            .next_in = src, .avail_in = (uInt)packed, .next_out = out, .avail_out = (uInt)size + 1};
        ok = out && inflateInit2(&z, -MAX_WBITS) == Z_OK;
        if (ok) {
            ok = inflate(&z, Z_FINISH) == Z_STREAM_END && z.total_out == size && z.total_in == packed;
            inflateEnd(&z);
        }
        free(src);
    }
    if (!ok || crc32(0, out, size) != le32(entry + 16)) {
        free(out);
        return STATUS(UNSUPPORTED);
    }
    return (Member){FOUND, {out, size}};
}

static Member zip_extract(FILE *f, const byte *end, size_t pos, Bytes key, size_t limit) {
    size_t count = le16(end + 10), length = le32(end + 12), offset = le32(end + 16);
    if (le32(end + 4) || count != le16(end + 8) || count == UINT16_MAX || length > stream_limit ||
        offset == UINT32_MAX || offset > pos || pos - offset != length)
        return STATUS(UNSUPPORTED);
    byte *dir = malloc(length + 1);
    Member result = STATUS(UNSUPPORTED);
    if (!dir || !read_at(f, offset, dir, length)) goto done;
    const byte *selected = NULL;
    for (size_t i = 0, at = 0; i < count; i++) {
        const byte *e = dir + at;
        if (length - at < 46 || memcmp(e, "PK\001\002", 4) || le16(e + 34)) goto done;
        Bytes name = {dir + at + 46, le16(e + 28)};
        size_t step = 46 + name.n + le16(e + 30) + le16(e + 32);
        if (step > length - at || memchr(name.p, 0, name.n)) goto done;
        at += step;
        if (!name.n || name.p[name.n - 1] == '/') continue;
        /* ZIP without the UTF-8 flag can use CP437 instead of UTF-8. */
        if (!(le16(e + 8) & 0x800))
            for (size_t j = 0; j < name.n; j++)
                if (name.p[j] >= 128) goto done;
        int rank = match_name(name, key);
        if (rank == 2) {
            selected = e;
            break;
        }
        if (rank && !selected) selected = e;
    }
    result = selected ? zip_read(f, offset, selected, limit) : STATUS(MISSING);
done:
    free(dir);
    return result;
}

/* Parse numeric fields without reading past their fixed-width headers. */
static bool octal(const byte *p, size_t n, size_t *value) {
    size_t v = 0;
    while (n && *p == ' ') {
        n--;
        p++;
    }
    while (n && *p >= '0' && *p <= '7') {
        if (v > SIZE_MAX / 8) return false;
        v = v * 8 + *p++ - '0';
        n--;
    }
    while (n && (*p == 0 || *p == ' ')) {
        p++;
        n--;
    }
    *value = v;
    return !n;
}

static bool tar_header(const byte *p) {
    size_t sum = 0, check;
    for (int i = 0; i < 512; i++) sum += i >= 148 && i < 156 ? ' ' : p[i];
    return octal(p + 148, 8, &check) && check == sum;
}

static bool zero_block(const byte *p) {
    static const byte zeros[512] = {0};
    return !memcmp(p, zeros, sizeof zeros);
}

static bool pax_path(Bytes body, Bytes *path) {
    while (body.n) {
        size_t size = 0, i = 0;
        while (i < body.n && body.p[i] >= '0' && body.p[i] <= '9') {
            if (size > body.n / 10) return false;
            size = 10 * size + body.p[i++] - '0';
        }
        if (size > body.n || size < i + 3 || body.p[i] != ' ' || body.p[size - 1] != '\n') return false;
        Bytes record = {body.p + i + 1, size - i - 2};
        if (record.n >= 5 && !memcmp(record.p, "path=", 5)) *path = (Bytes){record.p + 5, record.n - 5};
        if ((record.n >= 5 && !memcmp(record.p, "size=", 5)) ||
            (record.n >= 10 && !memcmp(record.p, "GNU.sparse", 10)))
            return false;
        body.p += size;
        body.n -= size;
    }
    return true;
}

static Member tar_extract(Bytes tar, Bytes key, size_t limit) {
    Bytes path = {0}, selected = {0};
    int best = 0;
    while (tar.n >= 512 && !zero_block(tar.p)) {
        byte *p = tar.p;
        size_t size;
        if (!tar_header(p) || !octal(p + 124, 12, &size) || size > tar.n - 512)
            return STATUS(UNSUPPORTED);
        size_t skip = 512 + ((size + 511) & ~(size_t)511);
        if (skip > tar.n) return STATUS(UNSUPPORTED);
        tar.p += skip;
        tar.n -= skip;
        Bytes body = {p + 512, size};
        int type = p[156];
        if (type == 'L') {
            path = (Bytes){body.p, strnlen((char *)body.p, size)};
            continue;
        }
        if (type == 'K') continue;
        if (type == 'x') {
            if (!pax_path(body, &path)) return STATUS(UNSUPPORTED);
            continue;
        }
        if (type == 'g' || type == 'S') return STATUS(UNSUPPORTED);
        byte full[256];
        Bytes name = {p, strnlen((char *)p, 100)};
        if (path.p)
            name = path;
        else if (p[345] && !memcmp(p + 257, "ustar\0", 6)) {
            size_t prefix = strnlen((char *)p + 345, 155);
            memcpy(full, p + 345, prefix);
            full[prefix] = '/';
            memcpy(full + prefix + 1, name.p, name.n);
            name = (Bytes){full, prefix + 1 + name.n};
        }
        path = (Bytes){0};
        int rank = match_name(name, key);
        if (rank > best) {
            best = rank;
            selected = type == 0 || type == '0' || type == '7' ? body : (Bytes){0};
            if (rank == 2) break;
        }
    }
    return selected.p ? member_copy(selected, limit) : STATUS(MISSING);
}

/* A gzip stream may wrap an entire tar, where the limit applies to one
   member only.  Classify the first block before limiting raw content. */
static Member gunzip(Bytes input, size_t limit) {
    size_t cap = 512, used = 0, max = stream_limit;
    byte *out = malloc(cap);
    z_stream z = {.next_in = input.p, .avail_in = (uInt)input.n};
    if (!out || inflateInit2(&z, 16 + MAX_WBITS) != Z_OK) {
        free(out);
        return STATUS(UNSUPPORTED);
    }
    Status status = UNSUPPORTED;
    for (;;) {
        z.next_out = out + used;
        z.avail_out = (uInt)(cap - used);
        int rc = inflate(&z, Z_NO_FLUSH);
        used = z.total_out;
        if (rc == Z_STREAM_END) {
            if (!z.avail_in) status = FOUND;
            break;
        }
        if (rc != Z_OK || used < cap) break;
        if (cap == 512 && limit && limit < max && !tar_header(out) && !zero_block(out)) max = limit + 1;
        if (cap >= max) {
            if (limit && max == limit + 1) status = TOO_LARGE;
            break;
        }
        cap = cap * 2 < max ? cap * 2 : max;
        byte *larger = realloc(out, cap);
        if (!larger) break;
        out = larger;
    }
    inflateEnd(&z);
    if (status == FOUND) return (Member){FOUND, {out, used}};
    free(out);
    return STATUS(status);
}

static Member extract_stream(FILE *f, size_t size, Bytes key, size_t limit) {
    size_t tail_size = size < 65557 ? size : 65557;
    byte tail[65557];
    if (!read_at(f, size - tail_size, tail, tail_size)) return STATUS(UNSUPPORTED);
    for (size_t i = tail_size; i >= 22; i--) {
        byte *p = tail + i - 22;
        if (!memcmp(p, "PK\005\006", 4) && le16(p + 20) == tail_size - i)
            return zip_extract(f, p, size - tail_size + i - 22, key, limit);
    }
    if (size > stream_limit) return STATUS(UNSUPPORTED);
    Bytes contents = {malloc(size + 1), size};
    if (!contents.p || !read_at(f, 0, contents.p, size)) {
        free(contents.p);
        return STATUS(UNSUPPORTED);
    }
    bool gzip = size >= 2 && contents.p[0] == 31 && contents.p[1] == 139;
    if (gzip) {
        Member expanded = gunzip(contents, limit);
        free(contents.p);
        if (expanded.status != FOUND) return expanded;
        contents = expanded.bytes;
    }
    Member result;
    if (contents.n >= 512 && (tar_header(contents.p) || zero_block(contents.p)))
        result = tar_extract(contents, key, limit);
    else if (gzip) {
        /* As in omnidiff--archive-extract-py a bare gzip has a single member. */
        if (!limit || contents.n <= limit) return (Member){FOUND, contents};
        result = STATUS(TOO_LARGE);
    } else
        result = STATUS(UNSUPPORTED);
    free(contents.p);
    return result;
}

static Member extract_file(Bytes path, Bytes key, size_t limit) {
    const char *name = (char *)path.p;
    if (!path.n || !strcmp(name, "/dev/null")) return STATUS(MISSING);
    struct stat st;
    if (stat(name, &st) || !S_ISREG(st.st_mode)) return STATUS(MISSING);
    FILE *f = fopen(name, "rb");
    if (!f) return STATUS(UNSUPPORTED);
    Member member = fstat(fileno(f), &st) || !S_ISREG(st.st_mode) || st.st_size < 0 ||
                            (uintmax_t)st.st_size > SIZE_MAX
                        ? STATUS(UNSUPPORTED)
                        : extract_stream(f, (size_t)st.st_size, key, limit);
    fclose(f);
    return member;
}

static emacs_value archive_extract(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data) {
    (void)argc;
    (void)data;
    emacs_value result = e->intern(e, "unsupported");
    intmax_t max = e->extract_integer(e, args[3]);
    if (pending(e)) return result;
    Bytes strings[3] = {0};
    Member sides[2] = {0};
    for (int i = 0; i < 3; i++) {
        if (i < 2 && !e->is_not_nil(e, args[i])) continue;
        strings[i] = copy_string(e, args[i]);
        if (!strings[i].p || memchr(strings[i].p, 0, strings[i].n)) goto cleanup;
    }
    for (int i = 0; i < 2; i++) {
        sides[i] = extract_file(strings[i], strings[2], max > 0 ? max : 0);
        if (sides[i].status == TOO_LARGE) {
            result = e->intern(e, "too-large");
            goto cleanup;
        }
        if (sides[i].status == UNSUPPORTED) goto cleanup;
    }
    result = cons(e, binary(e, sides[0].bytes), binary(e, sides[1].bytes));
cleanup:
    for (int i = 0; i < 3; i++) free(strings[i].p);
    for (int i = 0; i < 2; i++) free(sides[i].bytes.p);
    return result;
}

typedef struct {
    const byte *src;
    char *dst;
    size_t triplets;
} Base64Work;

static const char b64_alphabet[] =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

static void b64_chunk(void *ctx, size_t idx) {
    Base64Work *w = ctx;
    size_t step = 16384, lo = idx * step, hi = lo + step < w->triplets ? lo + step : w->triplets;
    const byte *s = w->src + lo * 3;
    char *d = w->dst + lo * 4;
    for (size_t i = lo; i < hi; i++, s += 3, d += 4) {
        uint32_t v = ((uint32_t)s[0] << 16) | ((uint32_t)s[1] << 8) | s[2];
        d[0] = b64_alphabet[(v >> 18) & 63];
        d[1] = b64_alphabet[(v >> 12) & 63];
        d[2] = b64_alphabet[(v >> 6) & 63];
        d[3] = b64_alphabet[v & 63];
    }
}

static emacs_value base64_encode(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data) {
    (void)argc;
    (void)data;
    Bytes in = copy_string(e, args[0]);
    if (!in.p) return pending(e) ? e->intern(e, "nil") : e->make_string(e, "", 0);
    size_t triplets = in.n / 3, rem = in.n % 3, out_len = (triplets + (rem ? 1 : 0)) * 4;
    char *out = malloc(out_len + 1);
    if (!out) {
        free(in.p);
        e->non_local_exit_signal(e, e->intern(e, "memory-full"), e->intern(e, "nil"));
        return e->intern(e, "nil");
    }
    Base64Work w = {in.p, out, triplets};
    size_t chunks = (triplets + 16383) / 16384;
#ifdef __APPLE__
    if (chunks > 1)
        dispatch_apply_f(chunks, DISPATCH_APPLY_AUTO, &w, b64_chunk);
    else
#endif
        for (size_t c = 0; c < chunks; c++) b64_chunk(&w, c);
    if (rem) {
        const byte *s = in.p + triplets * 3;
        char *d = out + triplets * 4;
        uint32_t v = ((uint32_t)s[0] << 16) | (rem == 2 ? ((uint32_t)s[1] << 8) : 0);
        d[0] = b64_alphabet[(v >> 18) & 63];
        d[1] = b64_alphabet[(v >> 12) & 63];
        d[2] = rem == 2 ? b64_alphabet[(v >> 6) & 63] : '=';
        d[3] = '=';
    }
    free(in.p);
    emacs_value res = e->make_unibyte_string(e, out, out_len);
    free(out);
    return res;
}

static emacs_value available(emacs_env *e, ptrdiff_t argc, emacs_value *args, void *data) {
    (void)argc;
    (void)args;
    (void)data;
    return e->intern(e, "t");
}

int emacs_module_init(struct emacs_runtime *rt) {
    emacs_env *e = rt->get_environment(rt);
    if (e->size < (ptrdiff_t)sizeof(struct emacs_env_28)) return 1;
    static const struct {
        const char *name;
        int min, max;
        emacs_function fn;
        const char *doc;
    } exports[] = {
        {"omnidiff-core-image-spotlight", 5, 5, spotlight,
         "Compare BEFORE and AFTER bytes with STYLE, DARK-P and FUZZ.  Return a PNG or a side-by-side "
         "pair, or nil."},
        {"omnidiff-core-image-mask", 5, 5, mask,
         "Return a mask PNG for BEFORE, AFTER, DARK-P, HIGHLIGHT-HEX and FUZZ, or nil."},
        {"omnidiff-core-archive-extract", 4, 4, archive_extract,
         "Extract KEY from BEFORE and AFTER up to MAX-BYTES each.  Return a pair, too-large or "
         "unsupported."},
        {"omnidiff-core-available-p", 0, 0, available,
         "Return non-nil when the native operations are loaded."},
        {"omnidiff-core-lcs", 2, 3, lcs,
         "Return matched index pairs for string vectors A and B.  Optional MAX-CELLS limits the middle "
         "table."},
        {"omnidiff-core-base64", 1, 1, base64_encode,
         "Base64-encode unibyte BYTES without line breaks using parallel chunks."},
    };
    for (size_t i = 0; i < sizeof exports / sizeof *exports; i++) {
        emacs_value fn =
            e->make_function(e, exports[i].min, exports[i].max, exports[i].fn, exports[i].doc, NULL);
        e->funcall(e, e->intern(e, "fset"), 2, (emacs_value[]){e->intern(e, exports[i].name), fn});
        if (pending(e)) return 2;
    }
    e->funcall(e, e->intern(e, "provide"), 1, (emacs_value[]){e->intern(e, "omnidiff-core-native")});
    e->funcall(e, e->intern(e, "provide"), 1, (emacs_value[]){e->intern(e, "omnidiff-core")});
    return pending(e) ? 3 : 0;
}
