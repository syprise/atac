/* Atac yerel kod çalışma zamanı, bölüm B: yerleşikler, karşılaştırma, gösterim, GC, başlatma.
   Üretilen tablolardan (CITAB, RITAB, CI_* makroları) sonra gelir. */

static inline Val mk_con(int ci, Val arg) {
  Obj *o = alloc_words(3);
  o->h = MKH(K_CON, CITAB[ci].tag, 2);
  o->w[0] = INT(ci);
  o->w[1] = arg;
  return (Val)o;
}
static inline Val mk_confn(int ci) {
  Obj *o = alloc_words(2);
  o->h = MKH(K_CONFN, CITAB[ci].tag, 1);
  o->w[0] = INT(ci);
  return (Val)o;
}
static inline Val mk_cons(Val h, Val t) {
  Val two[2] = { h, t };
  Val tp = mk_tuple(2, two);
  return mk_con(CI_CONS, tp);
}

/* ---------------------------------------------------------------- UTF-8 */
static int utf8_of_code(int64_t c, char *b) {
  if (c < 0 || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF)) return -1;
  if (c < 0x80) { b[0] = (char)c; return 1; }
  if (c < 0x800) { b[0] = (char)(0xC0 | (c >> 6)); b[1] = (char)(0x80 | (c & 0x3F)); return 2; }
  if (c < 0x10000) {
    b[0] = (char)(0xE0 | (c >> 12)); b[1] = (char)(0x80 | ((c >> 6) & 0x3F)); b[2] = (char)(0x80 | (c & 0x3F));
    return 3;
  }
  b[0] = (char)(0xF0 | (c >> 18)); b[1] = (char)(0x80 | ((c >> 12) & 0x3F));
  b[2] = (char)(0x80 | ((c >> 6) & 0x3F)); b[3] = (char)(0x80 | (c & 0x3F));
  return 4;
}

static size_t utf8_length(const char *s, size_t n) {
  size_t k = 0;
  for (size_t i = 0; i < n; i++) if (((unsigned char)s[i] & 0xC0) != 0x80) k++;
  return k;
}

/* i. karakterin bayt konumu (OCaml utf8_sub içindeki byte_of ile aynı) */
static size_t utf8_byte_of(const char *s, size_t n, size_t k) {
  size_t cnt = 0, i = 0;
  while (i < n && cnt < k) {
    i++;
    while (i < n && ((unsigned char)s[i] & 0xC0) == 0x80) i++;
    cnt++;
  }
  return i;
}

/* OCaml Bytes.get_utf_8_uchar: (kod noktası, uzunluk); geçersizse U+FFFD */
static int64_t utf8_decode(const unsigned char *s, size_t n, size_t i, size_t *len) {
  unsigned b0 = s[i];
  size_t mx = n - 1;
#define CONT(b, lo, hi) ((b) >= (lo) && (b) <= (hi))
  if (b0 < 0x80) { *len = 1; return b0; }
  if (b0 >= 0xC2 && b0 <= 0xDF) {
    if (i + 1 > mx) { *len = 1; return 0xFFFD; }
    unsigned b1 = s[i + 1];
    if (!CONT(b1, 0x80, 0xBF)) { *len = 1; return 0xFFFD; }
    *len = 2; return ((b0 & 0x1F) << 6) | (b1 & 0x3F);
  }
  if (b0 >= 0xE0 && b0 <= 0xEF) {
    unsigned lo = 0x80, hi = 0xBF;
    if (b0 == 0xE0) lo = 0xA0;
    if (b0 == 0xED) hi = 0x9F;
    if (i + 1 > mx) { *len = 1; return 0xFFFD; }
    unsigned b1 = s[i + 1];
    if (!CONT(b1, lo, hi)) { *len = 1; return 0xFFFD; }
    if (i + 2 > mx) { *len = 2; return 0xFFFD; }
    unsigned b2 = s[i + 2];
    if (!CONT(b2, 0x80, 0xBF)) { *len = 2; return 0xFFFD; }
    *len = 3; return ((b0 & 0x0F) << 12) | ((b1 & 0x3F) << 6) | (b2 & 0x3F);
  }
  if (b0 >= 0xF0 && b0 <= 0xF4) {
    unsigned lo = 0x80, hi = 0xBF;
    if (b0 == 0xF0) lo = 0x90;
    if (b0 == 0xF4) hi = 0x8F;
    if (i + 1 > mx) { *len = 1; return 0xFFFD; }
    unsigned b1 = s[i + 1];
    if (!CONT(b1, lo, hi)) { *len = 1; return 0xFFFD; }
    if (i + 2 > mx) { *len = 2; return 0xFFFD; }
    unsigned b2 = s[i + 2];
    if (!CONT(b2, 0x80, 0xBF)) { *len = 2; return 0xFFFD; }
    if (i + 3 > mx) { *len = 3; return 0xFFFD; }
    unsigned b3 = s[i + 3];
    if (!CONT(b3, 0x80, 0xBF)) { *len = 3; return 0xFFFD; }
    *len = 4;
    return ((int64_t)(b0 & 0x07) << 18) | ((b1 & 0x3F) << 12) | ((b2 & 0x3F) << 6) | (b3 & 0x3F);
  }
  *len = 1; return 0xFFFD;
#undef CONT
}

/* ---------------------------------------------------------------- biçimleme */
static void fmt_float(double f, char *buf) {
  if (isnan(f)) { strcpy(buf, "nan"); return; }
  if (f == INFINITY) { strcpy(buf, "inf"); return; }
  if (f == -INFINITY) { strcpy(buf, "-inf"); return; }
  snprintf(buf, 64, "%.15g", f);
  if (strtod(buf, NULL) != f) {
    snprintf(buf, 64, "%.16g", f);
    if (strtod(buf, NULL) != f) snprintf(buf, 64, "%.17g", f);
  }
  if (!strchr(buf, '.') && !strchr(buf, 'e')) strcat(buf, ".");
}

typedef struct { char *p; size_t n, cap; } SB;
static void sb_put(SB *b, const char *s, size_t n) {
  if (b->n + n + 1 > b->cap) {
    b->cap = (b->n + n + 1) * 2 + 64;
    b->p = realloc(b->p, b->cap);
  }
  memcpy(b->p + b->n, s, n);
  b->n += n;
  b->p[b->n] = 0;
}
static void sb_str(SB *b, const char *s) { sb_put(b, s, strlen(s)); }

static const char *base_name(const char *s) {
  if (s[0] >= 'A' && s[0] <= 'Z') {
    const char *d = strrchr(s, '.');
    if (d) return d + 1;
  }
  return s;
}

static void show_v(SB *b, Val v, int atomic);

static int is_cons_cell(Val v) {
  return IS_KIND(v, K_CON) && OBJ(v)->w[1] != 0 && IS_KIND(OBJ(v)->w[1], K_TUPLE) && HSIZE(OBJ(v)->h) == 2 &&
         HSIZE(OBJ(OBJ(v)->w[1])->h) == 2;
}

static void show_v(SB *b, Val v, int atomic) {
  char tmp[96];
  if (IS_INT(v)) {
    int64_t n = TO_INT(v);
    if (n < 0 && atomic) snprintf(tmp, sizeof tmp, "(%lld)", (long long)n);
    else snprintf(tmp, sizeof tmp, "%lld", (long long)n);
    sb_str(b, tmp);
  } else if (v == V_TRUE) sb_str(b, "true");
  else if (v == V_FALSE) sb_str(b, "false");
  else if (v == V_UNIT) sb_str(b, "()");
  else if (IS_CHAR(v)) {
    int64_t c = CHAR_CP(v);
    if (c == 10) sb_str(b, "'\\n'");
    else if (c == 9) sb_str(b, "'\\t'");
    else if (c == 13) sb_str(b, "'\\r'");
    else if (c == 39) sb_str(b, "'\\''");
    else if (c == 92) sb_str(b, "'\\\\'");
    else {
      char u[8];
      int k = utf8_of_code(c, u);
      sb_str(b, "'");
      if (k > 0) sb_put(b, u, k);
      sb_str(b, "'");
    }
  } else if (IS_NULLCON(v)) {
    sb_str(b, base_name(CITAB[v >> 3].name));
  } else if (IS_PTR(v)) {
    switch (KIND(v)) {
    case K_FLOAT: {
      double f = FLT(v);
      fmt_float(f, tmp);
      if (f < 0.0 && atomic) { sb_str(b, "("); sb_str(b, tmp); sb_str(b, ")"); }
      else sb_str(b, tmp);
      break;
    }
    case K_STR: {
      sb_str(b, "\"");
      const char *s = STR_PTR(v);
      for (size_t i = 0; i < STR_LEN(v); i++) {
        switch (s[i]) {
        case '"': sb_str(b, "\\\""); break;
        case '\\': sb_str(b, "\\\\"); break;
        case '\n': sb_str(b, "\\n"); break;
        case '\t': sb_str(b, "\\t"); break;
        case '\r': sb_str(b, "\\r"); break;
        default: sb_put(b, &s[i], 1);
        }
      }
      sb_str(b, "\"");
      break;
    }
    case K_TUPLE: {
      int arr = HAUX(OBJ(v)->h) == 1;
      sb_str(b, arr ? "[|" : "(");
      for (size_t i = 0; i < HSIZE(OBJ(v)->h); i++) {
        if (i) sb_str(b, arr ? "; " : ", ");
        show_v(b, TUP(v, i), 0);
      }
      sb_str(b, arr ? "|]" : ")");
      break;
    }
    case K_CON: {
      const char *nm = base_name(CITAB[CON_CI(v)].name);
      if (!strcmp(nm, "::")) {
        sb_str(b, "[");
        Val c = v;
        int first = 1;
        while (is_cons_cell(c)) {
          if (!first) sb_str(b, "; ");
          first = 0;
          show_v(b, TUP(CON_ARG(c), 0), 0);
          c = TUP(CON_ARG(c), 1);
        }
        sb_str(b, "]");
      } else {
        size_t start = b->n;
        sb_str(b, nm);
        sb_str(b, " ");
        show_v(b, CON_ARG(v), 1);
        if (atomic) {
          sb_str(b, ")");
          memmove(b->p + start + 1, b->p + start, b->n - start);
          b->p[start] = '(';
          b->n++;
          b->p[b->n] = 0;
        }
      }
      break;
    }
    case K_REF:
      sb_str(b, "{contents = ");
      show_v(b, REF_V(v), 0);
      sb_str(b, "}");
      break;
    case K_RECORD: {
      const char *const *names = RITAB[TO_INT(OBJ(v)->w[0])];
      sb_str(b, "{");
      for (size_t i = 0; i + 1 < HSIZE(OBJ(v)->h); i++) {
        if (i) sb_str(b, "; ");
        sb_str(b, names[i]);
        sb_str(b, " = ");
        show_v(b, REC_F(v, i), 0);
      }
      sb_str(b, "}");
      break;
    }
    default: sb_str(b, "<fun>");
    }
  } else sb_str(b, "<fun>");
}
