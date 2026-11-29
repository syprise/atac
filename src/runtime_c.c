
/* ---------------------------------------------------------------- karşılaştırma */
static TLS int cmp_failed;
/* =, <>, <, >, <=, >= IEEE anlamlıdır (nan hiçbir şeye eşit/küçük/büyük değil, yapısal olarak da); `compare` toplam sıradır */
static TLS int cmp_ieee, cmp_unord;

static int fcmp(double x, double y) {
  if (cmp_ieee && (isnan(x) || isnan(y))) { cmp_unord = 1; return 0; }
  if (x < y) return -1;
  if (x > y) return 1;
  if (x == y) return 0;
  /* nan: OCaml compare nan nan = 0, nan < diğerleri */
  int xn = isnan(x), yn = isnan(y);
  if (xn && yn) return 0;
  return xn ? -1 : 1;
}

static int is_con(Val v) { return IS_NULLCON(v) || IS_KIND(v, K_CON); }

static int compare_values(Val a, Val b) {
  for (;;) {
    if (IS_INT(a) && IS_INT(b)) return (int64_t)a < (int64_t)b ? -1 : (a == b ? 0 : 1);
    if ((IS_SPEC(a) && IS_SPEC(b)) || (IS_CHAR(a) && IS_CHAR(b))) return a < b ? -1 : (a == b ? 0 : 1);
    if (is_con(a) && is_con(b)) {
      int ta = CON_TAG(a), tb = CON_TAG(b);
      if (ta != tb) return ta < tb ? -1 : 1;
      if (IS_NULLCON(a) || IS_NULLCON(b)) return 0;
      a = CON_ARG(a);
      b = CON_ARG(b);
      continue;
    }
    if (IS_PTR(a) && IS_PTR(b) && KIND(a) == KIND(b)) {
      switch (KIND(a)) {
      case K_FLOAT: return fcmp(FLT(a), FLT(b));
      case K_STR: {
        size_t la = STR_LEN(a), lb = STR_LEN(b);
        int r = memcmp(STR_PTR(a), STR_PTR(b), la < lb ? la : lb);
        if (r < 0) return -1;
        if (r > 0) return 1;
        return la < lb ? -1 : (la > lb ? 1 : 0);
      }
      case K_TUPLE: {
        size_t n = HSIZE(OBJ(a)->h), nb = HSIZE(OBJ(b)->h);
        if (n != nb) return n < nb ? -1 : 1;
        if (n == 0) return 0;
        for (size_t i = 0; i + 1 < n; i++) {
          int c = compare_values(TUP(a, i), TUP(b, i));
          if (c || cmp_failed || cmp_unord) return c;
        }
        a = TUP(a, n - 1);
        b = TUP(b, n - 1);
        continue;
      }
      case K_RECORD: {
        size_t n = HSIZE(OBJ(a)->h) - 1;
        for (size_t i = 0; i + 1 < n; i++) {
          int c = compare_values(REC_F(a, i), REC_F(b, i));
          if (c || cmp_failed || cmp_unord) return c;
        }
        a = REC_F(a, n - 1);
        b = REC_F(b, n - 1);
        continue;
      }
      case K_REF: a = REF_V(a); b = REF_V(b); continue;
      default: break;
      }
    }
    cmp_failed = 1;
    rt_fail("fonksiyon değerleri karşılaştırılamaz");
    return 0;
  }
}

/* ---------------------------------------------------------------- yerleşikler */
#define A0 a[0]
#define A1 a[1]
static void out_str(Val s) { fwrite(STR_PTR(s), 1, STR_LEN(s), stdout); }

static Val p_add(Val *a) { return a[0] + a[1] - 1; }
static Val p_sub(Val *a) { return a[0] - a[1] + 1; }
static Val p_mul(Val *a) { return (a[0] - 1) * (Val)TO_INT(a[1]) + 1; }
static Val p_div(Val *a) {
  int64_t d = TO_INT(a[1]);
  if (d == 0) return rt_fail("Division_by_zero");
  return INT(TO_INT(a[0]) / d);
}
static Val p_mod(Val *a) {
  int64_t d = TO_INT(a[1]);
  if (d == 0) return rt_fail("Division_by_zero");
  return INT(TO_INT(a[0]) % d);
}
static Val p_neg(Val *a) { return (Val)2 - a[0]; }
static Val p_fadd(Val *a) { return mk_float(FLT(a[0]) + FLT(a[1])); }
static Val p_fsub(Val *a) { return mk_float(FLT(a[0]) - FLT(a[1])); }
static Val p_fmul(Val *a) { return mk_float(FLT(a[0]) * FLT(a[1])); }
static Val p_fdiv(Val *a) { return mk_float(FLT(a[0]) / FLT(a[1])); }
static Val p_fneg(Val *a) { return mk_float(-FLT(a[0])); }
static Val p_sqrt(Val *a) { return mk_float(sqrt(FLT(a[0]))); }
static Val p_cat(Val *a) {
  size_t la = STR_LEN(a[0]), lb = STR_LEN(a[1]);
  Val r = mk_str_uninit(la + lb);
  memcpy(STR_PTR(r), STR_PTR(a[0]), la);
  memcpy(STR_PTR(r) + la, STR_PTR(a[1]), lb);
  STR_PTR(r)[la + lb] = 0;
  return r;
}

static int quick_cmp(Val x, Val y, int *r) {
  if ((IS_INT(x) && IS_INT(y)) || (IS_CHAR(x) && IS_CHAR(y)) || (IS_SPEC(x) && IS_SPEC(y))) {
    *r = (int64_t)x < (int64_t)y ? -1 : (x == y ? 0 : 1);
    return 1;
  }
  return 0;
}
#define DEFCMP(id, cond, unord) \
  static Val p_##id(Val *a) { \
    int c; \
    if (!quick_cmp(a[0], a[1], &c)) { \
      cmp_failed = 0; \
      cmp_ieee = 1; \
      cmp_unord = 0; \
      c = compare_values(a[0], a[1]); \
      cmp_ieee = 0; \
      if (cmp_failed) return 0; \
      if (cmp_unord) return BOOL(unord); \
    } \
    return BOOL(cond); \
  }
DEFCMP(eq, c == 0, 0)
DEFCMP(ne, c != 0, 1)
DEFCMP(lt, c < 0, 0)
DEFCMP(gt, c > 0, 0)
DEFCMP(le, c <= 0, 0)
DEFCMP(ge, c >= 0, 0)
static Val p_compare(Val *a) {
  int c;
  if (!quick_cmp(a[0], a[1], &c)) {
    cmp_failed = 0;
    c = compare_values(a[0], a[1]);
    if (cmp_failed) return 0;
  }
  return INT(c < 0 ? -1 : (c > 0 ? 1 : 0));
}
static Val p_not(Val *a) { return a[0] == V_TRUE ? V_FALSE : V_TRUE; }

static Val p_print_string(Val *a) { out_str(a[0]); return V_UNIT; }
static Val p_print_endline(Val *a) { out_str(a[0]); fputc('\n', stdout); return V_UNIT; }
static Val p_print_int(Val *a) { printf("%lld", (long long)TO_INT(a[0])); return V_UNIT; }
static Val p_print_float(Val *a) { char b[64]; fmt_float(FLT(a[0]), b); fputs(b, stdout); return V_UNIT; }
static Val p_print_newline(Val *a) { (void)a; fputc('\n', stdout); return V_UNIT; }
static Val p_string_of_int(Val *a) { char b[32]; int n = snprintf(b, sizeof b, "%lld", (long long)TO_INT(a[0])); return mk_str(b, n); }
static Val p_string_of_float(Val *a) { char b[64]; fmt_float(FLT(a[0]), b); return mk_str(b, strlen(b)); }

static int is_trim_ws(char c) { return c == ' ' || c == '\f' || c == '\n' || c == '\r' || c == '\t'; }
static void trim_range(const char *s, size_t n, size_t *b, size_t *e) {
  size_t i = 0, j = n;
  while (i < j && is_trim_ws(s[i])) i++;
  while (j > i && is_trim_ws(s[j - 1])) j--;
  *b = i; *e = j;
}

static int parse_digit(char c) {
  if (c >= '0' && c <= '9') return c - '0';
  if (c >= 'A' && c <= 'F') return c - 'A' + 10;
  if (c >= 'a' && c <= 'f') return c - 'a' + 10;
  return -1;
}
/* OCaml int_of_string (63 bit) */
static int ocaml_int_of_string(const char *s, size_t n, int64_t *out) {
  const char *p = s, *end = s + n;
  int sign = 1, base = 10, sgn = 1;
  if (p < end && *p == '-') { sign = -1; p++; } else if (p < end && *p == '+') p++;
  if (p + 1 < end && p[0] == '0') {
    switch (p[1]) {
    case 'x': case 'X': base = 16; sgn = 0; p += 2; break;
    case 'o': case 'O': base = 8; sgn = 0; p += 2; break;
    case 'b': case 'B': base = 2; sgn = 0; p += 2; break;
    case 'u': case 'U': sgn = 0; p += 2; break;
    }
  }
  if (p >= end) return 0;
  uint64_t threshold = ((uint64_t)-1) / base, res;
  int d = parse_digit(*p);
  if (d < 0 || d >= base) return 0;
  res = d;
  for (p++; p < end; p++) {
    char c = *p;
    if (c == '_') continue;
    d = parse_digit(c);
    if (d < 0 || d >= base) break;
    if (res > threshold) return 0;
    res = base * res + d;
    if (res < (uint64_t)d) return 0;
  }
  if (p != end) return 0;
  if (sgn) {
    uint64_t mx = (uint64_t)1 << 62;
    if (sign < 0) { if (res > mx) return 0; }
    else if (res >= mx) return 0;
  } else if (res >= ((uint64_t)1 << 63)) return 0;
  *out = sign < 0 ? (int64_t)(0 - res) : (int64_t)res;
  return 1;
}
static Val p_int_of_string(Val *a) {
  size_t b, e;
  trim_range(STR_PTR(a[0]), STR_LEN(a[0]), &b, &e);
  int64_t r;
  if (!ocaml_int_of_string(STR_PTR(a[0]) + b, e - b, &r)) return rt_fail("Failure: int_of_string");
  return INT(r);
}
static Val p_float_of_int(Val *a) { return mk_float((double)TO_INT(a[0])); }
static Val p_int_of_float(Val *a) {
  double f = FLT(a[0]);
  int64_t r;
  if (f >= -4611686018427387904.0 && f < 4611686018427387904.0) r = (int64_t)f;
  else r = 0;
  return INT(r);
}
static Val p_char_code(Val *a) { return INT(CHAR_CP(a[0])); }
static Val p_char_chr(Val *a) {
  int64_t n = TO_INT(a[0]);
  char u[8];
  if (utf8_of_code(n, u) < 0) return rt_fail("Invalid_argument: Char.chr");
  return CHAR(n);
}
static Val p_char_to_string(Val *a) {
  char u[8];
  int k = utf8_of_code(CHAR_CP(a[0]), u);
  if (k < 0) return rt_fail("Invalid_argument: Char.chr");
  return mk_str(u, k);
}
static Val p_print_char(Val *a) {
  char u[8];
  int k = utf8_of_code(CHAR_CP(a[0]), u);
  if (k < 0) return rt_fail("Invalid_argument: Char.chr");
  fwrite(u, 1, k, stdout);
  return V_UNIT;
}
/* Dizgi ASCII mi? Sonuç başlığın aux alanında önbelleklenir (0 bilinmiyor, 1 ASCII, 2 değil);
   dizgiler değişmezdir. ASCII dizgide karakter indeksi = bayt indeksi, String.get/length/sub O(1). */
static int str_is_ascii(Val v) {
  Obj *o = OBJ(v);
  int a = HAUX(o->h);
  if (a == 0) {
    const char *s = STR_PTR(v);
    size_t n = STR_LEN(v), i = 0;
    a = 1;
    for (; i + 8 <= n; i += 8) {
      uint64_t w;
      memcpy(&w, s + i, 8);
      if (w & 0x8080808080808080ULL) { a = 2; break; }
    }
    if (a == 1) for (; i < n; i++) if ((unsigned char)s[i] & 0x80) { a = 2; break; }
    o->h = (o->h & ~((uint64_t)0xffffff << 8)) | ((uint64_t)a << 8);
  }
  return a == 1;
}
static Val p_str_get(Val *a) {
  const char *s = STR_PTR(a[0]);
  size_t n = STR_LEN(a[0]);
  int64_t i = TO_INT(a[1]);
  if (str_is_ascii(a[0])) {
    if (i < 0 || (uint64_t)i >= n) return rt_fail("Invalid_argument: index out of bounds");
    return CHAR((unsigned char)s[i]);
  }
  if (i < 0 || (uint64_t)i >= utf8_length(s, n)) return rt_fail("Invalid_argument: index out of bounds");
  size_t b0 = utf8_byte_of(s, n, (size_t)i), b1 = utf8_byte_of(s, n, (size_t)i + 1);
  size_t len;
  int64_t cp = utf8_decode((const unsigned char *)s + b0, b1 - b0, 0, &len);
  return CHAR(cp);
}
static Val p_str_make(Val *a) {
  int64_t n = TO_INT(a[0]);
  if (n < 0) return rt_fail("Invalid_argument: String.make");
  char u[8];
  int k = utf8_of_code(CHAR_CP(a[1]), u);
  if (k < 0) return rt_fail("Invalid_argument: Char.chr");
  Val r = mk_str_uninit((size_t)n * k);
  char *p = STR_PTR(r);
  for (int64_t i = 0; i < n; i++) { memcpy(p, u, k); p += k; }
  *p = 0;
  return r;
}
static Val p_str_length(Val *a) { return INT(str_is_ascii(a[0]) ? STR_LEN(a[0]) : utf8_length(STR_PTR(a[0]), STR_LEN(a[0]))); }
static Val p_str_sub(Val *a) {
  const char *s = STR_PTR(a[0]);
  size_t n = STR_LEN(a[0]);
  int64_t st = TO_INT(a[1]), ln = TO_INT(a[2]);
  if (str_is_ascii(a[0])) {
    if (st < 0 || ln < 0 || (uint64_t)st + (uint64_t)ln > n) return rt_fail("Invalid_argument: String.sub");
    Val r = mk_str(s + st, (size_t)ln);
    OBJ(r)->h |= (uint64_t)1 << 8; /* ASCII dizgenin alt dizgisi de ASCII */
    return r;
  }
  if (st < 0 || ln < 0 || (uint64_t)st + (uint64_t)ln > utf8_length(s, n)) return rt_fail("Invalid_argument: String.sub");
  size_t b0 = utf8_byte_of(s, n, (size_t)st), b1 = utf8_byte_of(s, n, (size_t)(st + ln));
  return mk_str(s + b0, b1 - b0);
}
static int is_list_cell(Val v) { return IS_KIND(v, K_CON) && CON_ARG(v) != 0 && IS_KIND(CON_ARG(v), K_TUPLE) && HSIZE(OBJ(CON_ARG(v))->h) == 2; }
static Val p_str_concat(Val *a) {
  size_t ls = STR_LEN(a[0]), total = 0, cnt = 0;
  for (Val c = a[1]; is_list_cell(c); c = TUP(CON_ARG(c), 1)) { total += STR_LEN(TUP(CON_ARG(c), 0)); cnt++; }
  if (cnt > 1) total += ls * (cnt - 1);
  Val r = mk_str_uninit(total);
  char *p = STR_PTR(r);
  size_t k = 0;
  for (Val c = a[1]; is_list_cell(c); c = TUP(CON_ARG(c), 1)) {
    Val s = TUP(CON_ARG(c), 0);
    if (k++) { memcpy(p, STR_PTR(a[0]), ls); p += ls; }
    memcpy(p, STR_PTR(s), STR_LEN(s));
    p += STR_LEN(s);
  }
  *p = 0;
  return r;
}
static Val p_float_of_string(Val *a) {
  size_t b, e;
  trim_range(STR_PTR(a[0]), STR_LEN(a[0]), &b, &e);
  size_t n = e - b;
  char *tmp = malloc(n + 1), *d = tmp;
  for (size_t i = 0; i < n; i++) if (STR_PTR(a[0])[b + i] != '_') *d++ = STR_PTR(a[0])[b + i];
  *d = 0;
  char *endp;
  double f = 0;
  int ok = d != tmp;
  if (ok) { f = strtod(tmp, &endp); ok = (endp == d); }
  free(tmp);
  if (!ok) return rt_fail("Failure: float_of_string");
  return mk_float(f);
}
static Val p_read_file(Val *a) {
  const char *path = STR_PTR(a[0]);
  struct stat st;
  char msg[1024];
  FILE *f = fopen(path, "rb");
  if (!f) { snprintf(msg, sizeof msg, "Failure: %s: %s", path, strerror(errno)); return rt_fail(msg); }
  if (fstat(fileno(f), &st) == 0 && S_ISDIR(st.st_mode)) {
    fclose(f);
    snprintf(msg, sizeof msg, "Failure: %s: Is a directory", path);
    return rt_fail(msg);
  }
  fseek(f, 0, SEEK_END);
  long n = ftell(f);
  fseek(f, 0, SEEK_SET);
  Val r = mk_str_uninit(n);
  size_t got = fread(STR_PTR(r), 1, n, f);
  (void)got;
  STR_PTR(r)[n] = 0;
  fclose(f);
  return r;
}
static int g_argc;
static char **g_argv;
static Val p_sys_args(Val *a) {
  (void)a;
  Val l = NULLCON(CI_NIL);
  for (int i = g_argc - 1; i >= 1; i--) l = mk_cons(mk_str(g_argv[i], strlen(g_argv[i])), l);
  return l;
}
static Val p_str_to_list(Val *a) {
  const unsigned char *s = (const unsigned char *)STR_PTR(a[0]);
  size_t n = STR_LEN(a[0]);
  int64_t *cps = malloc((n + 1) * sizeof(int64_t));
  size_t k = 0, i = 0;
  while (i < n) {
    size_t len;
    cps[k++] = utf8_decode(s, n, i, &len);
    i += len;
  }
  Val l = NULLCON(CI_NIL);
  while (k > 0) l = mk_cons(CHAR(cps[--k]), l);
  free(cps);
  return l;
}
static Val p_str_of_list(Val *a) {
  SB b = { 0, 0, 0 };
  for (Val c = a[0]; is_list_cell(c); c = TUP(CON_ARG(c), 1)) {
    char u[8];
    int k = utf8_of_code(CHAR_CP(TUP(CON_ARG(c), 0)), u);
    if (k < 0) { free(b.p); return rt_fail("Invalid_argument: Char.chr"); }
    sb_put(&b, u, k);
  }
  Val r = mk_str(b.p ? b.p : "", b.n);
  free(b.p);
  return r;
}
static Val p_ref(Val *a) { return mk_ref(a[0]); }
static Val p_deref(Val *a) { return REF_V(a[0]); }
static Val p_assign(Val *a) { REF_V(a[0]) = a[1]; return V_UNIT; }
static Val p_raise(Val *a) {
  free(pending_msg);
  pending_msg = NULL;
  pending_exn = a[0];
  return 0;
}
static Val p_failwith(Val *a) { return rt_fail2("Failure: ", STR_PTR(a[0]), STR_LEN(a[0])); }
static Val p_exit(Val *a) { fflush(stdout); exit((int)TO_INT(a[0])); return 0; }
static Val p_write_file(Val *a) {
  const char *path = STR_PTR(a[0]);
  char msg[1024];
  FILE *f = fopen(path, "wb");
  if (!f) { snprintf(msg, sizeof msg, "Failure: %s: %s", path, strerror(errno)); return rt_fail(msg); }
  fwrite(STR_PTR(a[1]), 1, (size_t)STR_LEN(a[1]), f);
  fclose(f);
  return V_UNIT;
}
static Val p_obj_magic(Val *a) { return a[0]; }
static Val p_sys_command(Val *a) {
  int r;
  fflush(stdout);
  r = system(STR_PTR(a[0]));
  if (r != -1 && WIFEXITED(r)) r = WEXITSTATUS(r);
  return INT((int64_t)r);
}

#define FLT1(id, f) static Val p_##id(Val *a) { return mk_float(f(FLT(a[0]))); }
FLT1(floor, floor) FLT1(ceil, ceil) FLT1(sin, sin) FLT1(cos, cos) FLT1(tan, tan) FLT1(atan, atan) FLT1(exp, exp) FLT1(log, log)
static Val p_atan2(Val *a) { return mk_float(atan2(FLT(a[0]), FLT(a[1]))); }
static Val p_pow(Val *a) { return mk_float(pow(FLT(a[0]), FLT(a[1]))); }
static Val p_land(Val *a) { return INT(TO_INT(a[0]) & TO_INT(a[1])); }
static Val p_lor(Val *a) { return INT(TO_INT(a[0]) | TO_INT(a[1])); }
static Val p_lxor(Val *a) { return INT(TO_INT(a[0]) ^ TO_INT(a[1])); }
/* kayma sayısı 0..62 dışındaysa: lsl/lsr 0, asr işaret (OCaml gerçeklemesiyle aynı tanım) */
static Val p_lsl(Val *a) {
  int64_t n = TO_INT(a[1]);
  if (n < 0 || n > 62) return INT(0);
  return INT((int64_t)((uint64_t)TO_INT(a[0]) << n));
}
static Val p_lsr(Val *a) {
  int64_t n = TO_INT(a[1]);
  if (n < 0 || n > 62) return INT(0);
  return INT((int64_t)(((uint64_t)TO_INT(a[0]) & 0x7FFFFFFFFFFFFFFFULL) >> n));
}
static Val p_asr(Val *a) {
  int64_t n = TO_INT(a[1]), x = TO_INT(a[0]);
  if (n < 0 || n > 62) return INT(x < 0 ? -1 : 0);
  return INT(x >> n);
}
static Val p_input_line(Val *a) {
  size_t cap = 128, n = 0;
  char *b = malloc(cap);
  int c;
  (void)a;
  fflush(stdout);
  while ((c = getchar()) != EOF) {
    if (n + 1 >= cap) { cap *= 2; b = realloc(b, cap); }
    b[n++] = (char)c;
    if (c == '\n') break;
  }
  Val r = mk_str(b, n);
  free(b);
  return r;
}

/* Dizi = K_TUPLE nesnesi; Array.set yerinde yazar. Boş dizi tek bir statik nesnedir (GC'nin ileri işaretçisi için
   yük sözcüğü olmayan öbek ayrılamaz; statik nesneler taşınmaz). */
static struct { uint64_t h; Val pad; } empty_arr = { MKH(K_TUPLE, 1, 0) | H_STATIC, 0 };
static Val p_arr_make(Val *a) {
  int64_t n = TO_INT(a[0]);
  if (n < 0) return rt_fail("Invalid_argument: Array.make");
  if (n == 0) return (Val)&empty_arr;
  Obj *o = alloc_words((size_t)n + 1);
  o->h = MKH(K_TUPLE, 1, (size_t)n); /* aux = 1: dizi (gösterimde [|...|]) */
  for (int64_t i = 0; i < n; i++) o->w[i] = a[1];
  return (Val)o;
}
static Val p_arr_length(Val *a) { return INT((int64_t)HSIZE(OBJ(a[0])->h)); }
static Val p_arr_get(Val *a) {
  int64_t i = TO_INT(a[1]);
  if (i < 0 || (size_t)i >= HSIZE(OBJ(a[0])->h)) return rt_fail("Invalid_argument: index out of bounds");
  return TUP(a[0], i);
}
static Val p_arr_set(Val *a) {
  int64_t i = TO_INT(a[1]);
  if (i < 0 || (size_t)i >= HSIZE(OBJ(a[0])->h)) return rt_fail("Invalid_argument: index out of bounds");
  TUP(a[0], i) = a[2];
  return V_UNIT;
}
/* Hashtbl.hash: yapısal özet, en çok 64 düğüm; eşit değerler eşit özet verir */
static int64_t hmix(int64_t h, int64_t x) { return TO_INT(INT((int64_t)((uint64_t)h * 31u + (uint64_t)x))); }
static int64_t hash_val(Val v, int64_t h, int *budget) {
  if (*budget <= 0) return h;
  (*budget)--;
  if (IS_INT(v)) return hmix(h, TO_INT(v));
  if (IS_SPEC(v) || IS_CHAR(v)) return hmix(h, (int64_t)v);
  if (is_con(v)) {
    h = hmix(h, CON_TAG(v));
    if (IS_NULLCON(v)) return h;
    return hash_val(CON_ARG(v), h, budget);
  }
  if (IS_PTR(v)) {
    switch (KIND(v)) {
    case K_FLOAT: {
      double d = FLT(v);
      int64_t bits;
      if (d == 0.0) return hmix(h, 0);
      if (d != d) return hmix(h, 1);
      memcpy(&bits, &d, 8);
      return hmix(h, bits);
    }
    case K_STR:
      for (size_t i = 0; i < STR_LEN(v); i++) h = hmix(h, (unsigned char)STR_PTR(v)[i]);
      return h;
    case K_TUPLE:
      h = hmix(h, (int64_t)HSIZE(OBJ(v)->h));
      for (size_t i = 0; i < HSIZE(OBJ(v)->h); i++) h = hash_val(TUP(v, i), h, budget);
      return h;
    case K_RECORD:
      for (size_t i = 0; i + 1 < HSIZE(OBJ(v)->h); i++) h = hash_val(REC_F(v, i), h, budget);
      return h;
    case K_REF: return hash_val(REF_V(v), h, budget);
    default: break;
    }
  }
  return h;
}
static Val p_hash(Val *a) {
  int budget = 64;
  return INT(hash_val(a[0], 0, &budget) & 0x3FFFFFFF);
}

/* Printf.format_int/format_float: spec ayrıştırıcıdan gelir; yine de yalnızca güvenli karakterlere izin verilir (%n vb. yok) */
static int fmt_spec_ok(const char *s, size_t n, const char *convs) {
  if (n < 2 || n > 40 || s[0] != '%') return 0;
  for (size_t i = 1; i + 1 < n; i++) if (!strchr("-+ #0123456789.", s[i])) return 0;
  return strchr(convs, s[n - 1]) != NULL && s[n - 1] != 0;
}
static Val p_fmt_int(Val *a) {
  const char *spec = STR_PTR(a[0]);
  size_t sl = STR_LEN(a[0]);
  char f[64];
  if (!fmt_spec_ok(spec, sl, "duxXo")) return rt_fail("Invalid_argument: Printf.format_int");
  memcpy(f, spec, sl - 1);
  f[sl - 1] = 'l'; f[sl] = 'l'; f[sl + 1] = spec[sl - 1]; f[sl + 2] = 0;
  int64_t v = TO_INT(a[1]);
  char *buf;
  int n;
  if (spec[sl - 1] == 'd') n = snprintf(NULL, 0, f, (long long)v);
  else { v &= 0x7FFFFFFFFFFFFFFFLL; n = snprintf(NULL, 0, f, (unsigned long long)v); }
  buf = malloc((size_t)n + 1);
  if (spec[sl - 1] == 'd') snprintf(buf, (size_t)n + 1, f, (long long)v);
  else snprintf(buf, (size_t)n + 1, f, (unsigned long long)v);
  Val r = mk_str(buf, (size_t)n);
  free(buf);
  return r;
}
static Val p_fmt_float(Val *a) {
  const char *spec = STR_PTR(a[0]);
  size_t sl = STR_LEN(a[0]);
  char f[64];
  if (!fmt_spec_ok(spec, sl, "feEgG")) return rt_fail("Invalid_argument: Printf.format_float");
  memcpy(f, spec, sl);
  f[sl] = 0;
  double d = FLT(a[1]);
  int n = snprintf(NULL, 0, f, d);
  char *buf = malloc((size_t)n + 1);
  snprintf(buf, (size_t)n + 1, f, d);
  Val r = mk_str(buf, (size_t)n);
  free(buf);
  return r;
}

static Val p_str_byte_length(Val *a) { return INT((int64_t)STR_LEN(a[0])); }
static Val p_prerr_string(Val *a) { fflush(stdout); fwrite(STR_PTR(a[0]), 1, STR_LEN(a[0]), stderr); fflush(stderr); return V_UNIT; }
static Val p_sys_time(Val *a) { (void)a; return mk_float((double)clock() / (double)CLOCKS_PER_SEC); }
static struct termios tty_saved;
static int tty_have = 0;
static void tty_restore(void) { if (tty_have) tcsetattr(0, TCSANOW, &tty_saved); }
static void tty_on_int(int sg) { (void)sg; g_intr = 1; gc_flag = 1; }
static Val p_tty_isatty(Val *a) { (void)a; return BOOL(isatty(0)); }
static Val p_tty_raw(Val *a) {
  g_intr = 0;
  if (a[0] == V_TRUE) {
    if (!tty_have) { if (tcgetattr(0, &tty_saved) != 0) return V_UNIT; tty_have = 1; atexit(tty_restore);
      struct sigaction sa; memset(&sa, 0, sizeof sa); sa.sa_handler = tty_on_int; sigemptyset(&sa.sa_mask);
      sigaction(SIGINT, &sa, NULL); }
    struct termios t = tty_saved;
    t.c_lflag &= ~(ICANON | ECHO | ISIG);
    t.c_cc[VMIN] = 1; t.c_cc[VTIME] = 0;
    tcsetattr(0, TCSANOW, &t);
  } else tty_restore();
  return V_UNIT;
}
static Val p_tty_read_byte(Val *a) {
  (void)a; fflush(stdout);
  unsigned char c; ssize_t n;
  do { n = read(0, &c, 1); } while (n < 0 && errno == EINTR);
  return INT(n == 1 ? (int64_t)c : -1);
}
static Val p_tty_byte_ready(Val *a) { struct pollfd p = { 0, POLLIN, 0 }; return BOOL(poll(&p, 1, (int)TO_INT(a[0])) > 0); }
static Val p_tty_width(Val *a) {
  (void)a; struct winsize w;
  if (ioctl(1, TIOCGWINSZ, &w) == 0 && w.ws_col > 0) return INT((int64_t)w.ws_col);
  return INT(80);
}
static Val p_sys_time_of_day(Val *a) {
  (void)a; time_t t = time(NULL); struct tm lt; localtime_r(&t, &lt);
  return INT((int64_t)(lt.tm_hour * 3600 + lt.tm_min * 60 + lt.tm_sec));
}
/* Efekt ilkelleri: argümanları saklayıp V_EFF döner; çağrı yeri (üretilen kod) çerçeve kurup eff_go() ile bağlam değiştirir */
#define g_eff_kind (D->eff_kind)
#define g_eff_a (D->eff_a)
static Val p_effect_run_raw(Val *a) { g_eff_kind = 1; g_eff_a[0] = a[0]; g_eff_a[1] = a[1]; g_eff_a[2] = a[2]; return V_EFF; }
static Val p_effect_perform_raw(Val *a) { g_eff_kind = 2; g_eff_a[0] = a[0]; return V_EFF; }
static Val p_effect_continue_raw(Val *a) { g_eff_kind = 3; g_eff_a[0] = a[0]; g_eff_a[1] = a[1]; g_eff_a[2] = a[2]; return V_EFF; }
static Val p_sys_getenv_list(Val *a) {
  char *k = malloc(STR_LEN(a[0]) + 1);
  memcpy(k, STR_PTR(a[0]), STR_LEN(a[0])); k[STR_LEN(a[0])] = 0;
  const char *v = getenv(k);
  free(k);
  Val nil = NULLCON(CI_NIL);
  return v ? mk_cons(mk_str(v, strlen(v)), nil) : nil;
}

static Val p_domain_native(Val *a); static Val p_domain_spawn_raw(Val *a); static Val p_domain_poll_raw(Val *a);
static Val p_domain_take_raw(Val *a); static Val p_domain_relax_raw(Val *a); static Val p_domain_dls_get(Val *a);
static Val p_domain_dls_set(Val *a); static Val p_atomic_load_raw(Val *a); static Val p_atomic_store_raw(Val *a);
static Val p_atomic_cas_raw(Val *a);

static const struct { const char *name; int arity; Val (*fn)(Val *); } PRIMTAB[] = {
#define X(id, n, ar) { n, ar, p_##id },
  PRIMS(X)
#undef X
};

static Val apply_prim(Val f, Val a) {
  int pid = (int)TO_INT(OBJ(f)->w[0]);
  size_t have = HSIZE(OBJ(f)->h) - 1;
  int ar = PRIMTAB[pid].arity;
  Val args[8];
  for (size_t i = 0; i < have; i++) args[i] = OBJ(f)->w[1 + i];
  args[have] = a;
  if ((int)have + 1 == ar) return PRIMTAB[pid].fn(args);
  Obj *o = alloc_words(have + 3);
  o->h = MKH(K_PRIM, 0, have + 2);
  o->w[0] = INT(pid);
  for (size_t i = 0; i <= have; i++) o->w[1 + i] = args[i];
  return (Val)o;
}
static Val apply_other(Val f, Val a) {
  if (IS_KIND(f, K_PRIM)) return apply_prim(f, a);
  if (IS_KIND(f, K_CONFN)) return mk_con(CON_CI(f), a);
  return rt_fail("iç hata: fonksiyon olmayan değer uygulandı");
}
static Val pap_of(Val f, Val a);

/* Runtime_error mesajını yakalanabilir exn değerine çevirir (0: çevrilemez) */
static Val exn_of_runtime(const char *m) {
  if (!strcmp(m, "Division_by_zero")) return NULLCON(CI_DIVZERO);
  size_t lm = strlen(m);
#define PRE(p, ci) \
  if (lm >= sizeof(p) - 1 && !strncmp(m, p, sizeof(p) - 1)) return mk_con(ci, mk_str(m + sizeof(p) - 1, lm - (sizeof(p) - 1)));
  PRE("Failure: ", CI_FAILURE)
  PRE("Invalid_argument: ", CI_INVALID_ARG)
  PRE("Match_failure: ", CI_MATCH_FAILURE)
#undef PRE
  return 0;
}

/* ---------------------------------------------------------------- GC (kopyalayan, Cheney) */
static void add_chunk(size_t nw) {
  Dom *d = D;
  size_t cap = nw + 1 > (size_t)ATAC_CHUNK_WORDS ? nw + 1 : (size_t)ATAC_CHUNK_WORDS;
  if (d->nchunks) d->chunks[d->nchunks - 1].used = (size_t)(d->hp - d->chunks[d->nchunks - 1].base);
  if (d->nchunks == d->capchunks) {
    d->capchunks = d->capchunks ? d->capchunks * 2 : 16;
    d->chunks = realloc(d->chunks, d->capchunks * sizeof(Chunk));
  }
  Val *b = malloc(cap * sizeof(Val));
  if (!b) { fflush(stdout); fprintf(stderr, "Çalışma zamanı hatası: bellek tükendi\n"); exit(1); }
  d->chunks[d->nchunks].base = b;
  d->chunks[d->nchunks].cap = cap;
  d->chunks[d->nchunks].used = 0;
  d->nchunks++;
  d->hp = b;
  d->hlim = b + cap;
  d->alloc_since += cap * sizeof(Val);
  if (d->alloc_since >= gc_threshold) d->gcflag = 1;
}
static void heap_more(size_t nw) { add_chunk(nw); }

static void eff_gc_roots(void);
static Val fwd(Val v) {
  if (!IS_PTR(v)) return v;
  Obj *o = OBJ(v);
  uint64_t h = o->h;
  if ((h & 0x7f) == K_FWD) return o->w[0];
  if (h & H_STATIC) return v;
  size_t nw = 1 + HSIZE(h);
  Obj *n = alloc_words(nw);
  memcpy(n, o, nw * sizeof(Val));
  o->h = K_FWD;
  o->w[0] = (Val)n;
  return (Val)n;
}

/* Durdur-dünya kopyalama: çağıran alan D'dir; öteki alanlar (varsa) güvenli noktada durmuş ve gc_sp/gc_fsp kaydetmiştir.
   Tüm alanların kökleri tek bir yeni bölgeye (D'nin chunk'ları) kopyalanır; öteki alanların eski chunk'ları atılır ve
   ilk ayırmada yeniden edinilir (hp = hlim = NULL). */
static void gc_do(Val *sp, Frame *fsp) {
  Dom *me = D;
  me->gc_sp = sp; me->gc_fsp = fsp;
  Chunk *olds[MAX_DOMS]; size_t nolds[MAX_DOMS];
  for (int i = 0; i < ndoms; i++) {
    Dom *d = doms[i];
    if (d->state == DS_FREE) { olds[i] = NULL; nolds[i] = 0; continue; }
    if (d->state == DS_NEW || d->state == DS_DONE) { d->gc_sp = d->stk; d->gc_fsp = d->fr; } /* yığınsız: yalnızca init_fn/result/dls kökleri */
    if (d->nchunks) d->chunks[d->nchunks - 1].used = (size_t)(d->hp - d->chunks[d->nchunks - 1].base);
    olds[i] = d->chunks; nolds[i] = d->nchunks;
    d->chunks = NULL; d->nchunks = 0; d->capchunks = 0;
    d->hp = d->hlim = NULL;
  }
  add_chunk(0);
  for (size_t i = 0; i < NG; i++) G[i] = fwd(G[i]);
  for (int di = 0; di < ndoms; di++) {
    Dom *d = doms[di];
    if (d->state == DS_FREE) continue;
    for (Val *p = d->stk; p < d->gc_sp; p++) *p = fwd(*p);
    for (Frame *f = d->fr; f < d->gc_fsp; f++) f->self = fwd(f->self);
    for (size_t i = 0; i < d->nhs; i++) d->hs[i].self = fwd(d->hs[i].self);
    d->self = fwd(d->self);
    d->pexn = fwd(d->pexn);
    d->init_fn = fwd(d->init_fn); d->result = fwd(d->result); d->dls = fwd(d->dls);
    D = d; /* lif kökleri alan başınadır */
    eff_gc_roots();
    D = me;
  }
  size_t sc = 0, so = 0;
  for (;;) {
    Chunk *c = &me->chunks[sc];
    size_t end = (sc == me->nchunks - 1) ? (size_t)(me->hp - c->base) : c->used;
    if (so < end) {
      Obj *o = (Obj *)(c->base + so);
      uint64_t h = o->h;
      size_t n = HSIZE(h);
      int k = (int)(h & 0x7f);
      if (k != K_FLOAT && k != K_STR) {
        for (size_t i = 0; i < n; i++) o->w[i] = fwd(o->w[i]);
      }
      so += 1 + n;
    } else if (sc + 1 < me->nchunks) {
      sc++;
      so = 0;
    } else break;
  }
  size_t live = 0;
  for (size_t i = 0; i < me->nchunks; i++) live += (i == me->nchunks - 1 ? (size_t)(me->hp - me->chunks[i].base) : me->chunks[i].used) * sizeof(Val);
  for (int di = 0; di < ndoms; di++) {
    Dom *d = doms[di];
    if (d->state == DS_FREE) continue;
    for (size_t i = 0; i < nolds[di]; i++) free(olds[di][i].base);
    free(olds[di]);
    d->alloc_since = 0;
    d->gcflag = 0;
    if (d->state == DS_DONE && d->joined && d != me) { /* sonuç alındı ve eski chunk'lar atıldı: yuva serbest */
      if (d->nchunks) { for (size_t i = 0; i < d->nchunks; i++) free(d->chunks[i].base); free(d->chunks); }
      d->chunks = NULL; d->nchunks = d->capchunks = 0; d->hp = d->hlim = NULL;
      d->result = 0; d->dls = 0; d->state = DS_FREE;
    }
  }
#ifdef ATAC_GC_STRESS
  gc_threshold = ATAC_GC_MIN; (void)live;
#else
  gc_threshold = live > (size_t)ATAC_GC_MIN ? live : (size_t)ATAC_GC_MIN;
#endif
}

/* ---------------------------------------------------------------- durdur-dünya protokolü (çok alanlı mod)
   GC yalnızca üretilen kodun güvenli noktasında (P: etiketi: işlev girişi ya da döngü geri kenarı) başlar; o noktada tüm canlı
   değerler değer yığınında, çerçeve yığınında ve D->self'tedir. Bir alan GC isteyince lider olur: stw_active kurar, öteki çalışan
   (DS_RUN) alanların gcflag'ini 1 yapar ve hepsi bir güvenli noktada gc_collect'e girip (gc_sp/gc_fsp'lerini kaydedip) bekleyene
   kadar bekler; sonra gc_do tüm alanların köklerini tek bölgeye kopyalar, stw_gen artar, bekleyenler uyanır. Bitmiş (DS_DONE) ve
   henüz başlamamış (DS_NEW) alanlar durmuş sayılır (yığınları yoktur; init_fn/result/dls kökleri taranır). Alanlar yalnızca
   güvenli noktada ya da yerleşik içinde kısa süreli bloklanır; uzun bekleyişler (join, kilit, koşul) Atac kodunda yoklama
   (poll + relax) döngüleridir, bu yüzden her bekleyen alan güvenli noktalara ulaşır ve kilitlenme olmaz. */
#ifdef ATAC_MT
static pthread_mutex_t stw_mu = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t stw_cv = PTHREAD_COND_INITIALIZER;
static int stw_active, stw_stopped, stw_nrun = 1;
static unsigned stw_gen;
static void gc_collect(Val *sp, Frame *fsp) {
  Dom *me = D;
  me->gc_sp = sp; me->gc_fsp = fsp;
  pthread_mutex_lock(&stw_mu);
  if (stw_active) { /* başka bir alan lider: durup GC bitene kadar bekle */
    unsigned gen = stw_gen;
    stw_stopped++;
    pthread_cond_broadcast(&stw_cv);
    while (stw_gen == gen) pthread_cond_wait(&stw_cv, &stw_mu);
    pthread_mutex_unlock(&stw_mu);
    return;
  }
  if (!me->force_gc && me->alloc_since < gc_threshold && !g_intr) { /* bayat bayrak (GC az önce bitti) */
    me->gcflag = 0;
    pthread_mutex_unlock(&stw_mu);
    return;
  }
  me->force_gc = 0;
  stw_active = 1; stw_stopped = 0;
  for (int i = 0; i < ndoms; i++) if (doms[i]->state == DS_RUN && doms[i] != me) doms[i]->gcflag = 1;
  while (stw_stopped < stw_nrun - 1) pthread_cond_wait(&stw_cv, &stw_mu);
  gc_do(sp, fsp);
  stw_stopped = 0; stw_active = 0; stw_gen++;
  pthread_cond_broadcast(&stw_cv);
  pthread_mutex_unlock(&stw_mu);
}
#else
static void gc_collect(Val *sp, Frame *fsp) { gc_do(sp, fsp); }
#endif

/* ---------------------------------------------------------------- alanlar (Domain): spawn / poll / take / relax / dls */
static void *map_region(size_t bytes);
static void run_closure(Val f); /* üretilen kodda (HALT_CID ve run_from oradadır) */
static int64_t dom_uid_next = 1;
#define DOM_STK_WORDS ((size_t)1 << 24)
#define DOM_FR_WORDS ((size_t)1 << 22)
#ifdef ATAC_MT
static Dom *dom_by_uid(int64_t uid) {
  for (int i = 0; i < ndoms; i++) if (doms[i]->state != DS_FREE && doms[i]->uid == uid) return doms[i];
  return NULL;
}
static void *dom_thread(void *arg) {
  Dom *d = (Dom *)arg;
  D = d;
  pthread_mutex_lock(&stw_mu);
  while (stw_active) pthread_cond_wait(&stw_cv, &stw_mu); /* GC sürerken başlama (init_fn kökü GC'de güncellenir) */
  d->state = DS_RUN; stw_nrun++;
  pthread_mutex_unlock(&stw_mu);
  Val f = d->init_fn; d->init_fn = 0;
  run_closure(f);
  d->result = d->stk[0];
  void *s = d->stk, *fr = d->fr; Handler *hs = d->hs;
  d->stk = NULL; d->fr = NULL; d->hs = NULL; d->nhs = d->caphs = 0;
  d->gc_sp = NULL; d->gc_fsp = NULL;
  munmap(s, d->stk_words * sizeof(Val));
  munmap(fr, d->fr_words * sizeof(Frame));
  free(hs);
  pthread_mutex_lock(&stw_mu);
  __atomic_store_n(&d->state, DS_DONE, __ATOMIC_RELEASE);
  stw_nrun--;
  pthread_cond_broadcast(&stw_cv);
  pthread_mutex_unlock(&stw_mu);
  return NULL;
}
static Val p_domain_native(Val *a) {
  (void)a;
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  return INT(n < 1 ? 1 : n > MAX_DOMS ? MAX_DOMS : n);
}
static Val p_domain_spawn_raw(Val *a) {
  Val f = a[0];
  pthread_mutex_lock(&stw_mu);
  Dom *d = NULL;
  for (int i = 1; i < ndoms; i++) if (doms[i]->state == DS_FREE) { d = doms[i]; break; }
  if (!d && ndoms < MAX_DOMS) { d = calloc(1, sizeof(Dom)); doms[ndoms++] = d; }
  if (!d) { /* yuva yok: bir GC, değeri alınmış bitmiş alanların yuvalarını serbest bırakır; çağıran -1 görünce yeniden dener */
    D->force_gc = 1; D->gcflag = 1;
    pthread_mutex_unlock(&stw_mu);
    return INT(-1);
  }
  memset(d, 0, sizeof(Dom));
  d->unw = G_NOUNW;
  d->stk_words = DOM_STK_WORDS; d->fr_words = DOM_FR_WORDS;
  d->stk = map_region(d->stk_words * sizeof(Val)); d->stk_end = d->stk + d->stk_words - 64;
  d->fr = map_region(d->fr_words * sizeof(Frame)); d->fr_end = d->fr + d->fr_words - 4;
  d->init_fn = f; d->state = DS_NEW; d->uid = dom_uid_next++;
  d->gc_sp = d->stk; d->gc_fsp = d->fr;
  pthread_attr_t at; pthread_attr_init(&at);
  pthread_attr_setstacksize(&at, (size_t)64 << 20);
  pthread_attr_setdetachstate(&at, PTHREAD_CREATE_DETACHED);
  int rc = pthread_create(&d->thr, &at, dom_thread, d);
  pthread_attr_destroy(&at);
  int64_t uid = d->uid;
  if (rc != 0) {
    munmap(d->stk, d->stk_words * sizeof(Val)); munmap(d->fr, d->fr_words * sizeof(Frame));
    d->stk = NULL; d->fr = NULL; d->state = DS_FREE;
    pthread_mutex_unlock(&stw_mu);
    return rt_fail("Failure: Domain.spawn: iş parçacığı oluşturulamadı");
  }
  pthread_mutex_unlock(&stw_mu);
  return INT(uid);
}
/* bitti mi? (tanınmayan/alınmış tutaç: true; take_raw hata verir) */
static Val p_domain_poll_raw(Val *a) {
  int64_t uid = TO_INT(a[0]);
  pthread_mutex_lock(&stw_mu);
  Dom *d = dom_by_uid(uid);
  int done = !d || d->state == DS_DONE;
  pthread_mutex_unlock(&stw_mu);
  return BOOL(done);
}
static Val p_domain_take_raw(Val *a) {
  int64_t uid = TO_INT(a[0]);
  pthread_mutex_lock(&stw_mu);
  Dom *d = dom_by_uid(uid);
  if (!d || d->state != DS_DONE || d->joined) { pthread_mutex_unlock(&stw_mu); return rt_fail("Failure: Domain.join: sonuç yok ya da alan zaten birleştirildi"); }
  Val r = d->result;
  d->joined = 1; d->uid = -1;
  pthread_mutex_unlock(&stw_mu);
  return r;
}
/* n: art arda bekleme sayısı; ilk birkaçında yalnızca CPU'yu bırak, sonra kısa uyku (bekleyen alan CPU yakmasın) */
static Val p_domain_relax_raw(Val *a) {
  int64_t n = TO_INT(a[0]);
  if (n < 64) sched_yield();
  else { struct timespec ts = { 0, n < 256 ? 20000 : 200000 }; nanosleep(&ts, NULL); }
  return V_UNIT;
}
#else
static Val p_domain_native(Val *a) { (void)a; return INT(0); }
static Val p_domain_spawn_raw(Val *a) { (void)a; return rt_fail("Failure: Domain.spawn_raw: bu program çok alanlı (ATAC_MT) derlenmedi"); }
static Val p_domain_poll_raw(Val *a) { (void)a; return V_TRUE; }
static Val p_domain_take_raw(Val *a) { (void)a; return rt_fail("Failure: Domain.take_raw: bu program çok alanlı (ATAC_MT) derlenmedi"); }
static Val p_domain_relax_raw(Val *a) { (void)a; return V_UNIT; }
#endif
static Val p_domain_dls_get(Val *a) { (void)a; return D->dls ? D->dls : NULLCON(CI_NIL); }
static Val p_domain_dls_set(Val *a) { D->dls = a[0]; return V_UNIT; }
/* Atomic: ref hücresi üzerinde sıralı tutarlı (seq_cst) işlemler; karşılaştırma fiziksel (sözcük) eşitliktir.
   cas 1/0 (int) döner: 3 argümanlı yerleşikler apply_other yolundan geçer ve V_FALSE (= V_EFF) orada efekt sanılırdı. */
static Val p_atomic_load_raw(Val *a) { return __atomic_load_n(&REF_V(a[0]), __ATOMIC_SEQ_CST); }
static Val p_atomic_store_raw(Val *a) { __atomic_store_n(&REF_V(a[0]), a[1], __ATOMIC_SEQ_CST); return V_UNIT; }
static Val p_atomic_cas_raw(Val *a) {
  Val e = a[1];
  return INT(__atomic_compare_exchange_n(&REF_V(a[0]), &e, a[2], 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST) ? 1 : 0);
}

/* pap: f (çok parametreli kod) kapanışına bir argüman ekler */
static Val pap_of(Val f, Val a);

/* ---------------------------------------------------------------- başlatma */
static void *map_region(size_t bytes) {
  void *p = mmap(NULL, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (p == MAP_FAILED) { fprintf(stderr, "iç hata: bellek ayrılamadı\n"); exit(2); }
  return p;
}
static void rt_init(int argc, char **argv, size_t nglobals) {
  g_argc = argc;
  g_argv = argv;
  setvbuf(stdout, NULL, _IOFBF, 1 << 16);
  D = &dom_main;
  STK = map_region(STK_MAX * sizeof(Val));
  STK_END = STK + STK_MAX - 64;
  FR = map_region(FR_MAX * sizeof(Frame));
  FR_END = FR + FR_MAX - 4;
  NG = nglobals;
  G = malloc((nglobals + 1) * sizeof(Val));
  for (size_t i = 0; i < nglobals; i++) G[i] = V_UNIT;
  add_chunk(0);
}
static void rt_fatal_msg(const char *m) {
  fflush(stdout);
  fputs(m, stderr);
  exit(1);
}

/* ---- yardımcılar (üretilen kod tarafından kullanılır) ---- */
static Val pap_of(Val f, Val a) {
  int w = CODEINFO[CLOS_CID(f)].wrap;
  size_t n = HSIZE(OBJ(f)->h) - 1;
  Obj *o = mk_clos_raw(w, n + 1);
  for (size_t i = 0; i < n; i++) o->w[1 + i] = OBJ(f)->w[1 + i];
  o->w[1 + n] = a;
  return (Val)o;
}
static inline int str_eq(Val a, Val b) {
  return IS_KIND(a, K_STR) && STR_LEN(a) == STR_LEN(b) && memcmp(STR_PTR(a), STR_PTR(b), STR_LEN(a)) == 0;
}
static void set_reraise(Val marker, Val x) {
  if (IS_KIND(marker, K_STR)) rt_fail2("", STR_PTR(marker), STR_LEN(marker));
  else { free(pending_msg); pending_msg = NULL; pending_exn = x; }
}
static inline void push_handler(Frame *fsp, Val *sp, Val *fp, Val self, uint64_t lbl, int dd) {
  Dom *d = D;
  if (d->nhs == d->caphs) { d->caphs = d->caphs ? d->caphs * 2 : 64; d->hs = realloc(d->hs, d->caphs * sizeof(Handler)); }
  Handler *h = &d->hs[d->nhs++];
  h->fsp = fsp; h->sp = sp; h->fp = fp; h->self = self; h->lbl = lbl; h->dd = dd;
}

static void uncaught(void) __attribute__((noreturn));
static void uncaught(void) {
  fflush(stdout);
  if (pending_msg) fprintf(stderr, "Çalışma zamanı hatası: %s\n", pending_msg);
  else {
    SB b = { 0, 0, 0 };
    show_v(&b, pending_exn, 0);
    fprintf(stderr, "Çalışma zamanı hatası: yakalanmamış istisna %s\n", b.p);
  }
  exit(1);
}
static void stack_overflow(void) __attribute__((noreturn));
static void stack_overflow(void) {
  fflush(stdout);
  fputs("Çalışma zamanı hatası: Stack_overflow: özyineleme çok derin\n", stderr);
  exit(1);
}
static void eff_abort(void);
/* istisna dağıtımı: işleyici varsa durumu geri kurar ve işleyicinin hedefini döner */
static uint64_t do_raise(void) {
  for (;;) {
    if (hs_n == 0) { if (g_cur_fiber) { eff_abort(); continue; } uncaught(); }
    Handler *h = &D->hs[--hs_n];
    Val x, marker;
    if (pending_msg) {
      x = exn_of_runtime(pending_msg);
      if (!x) continue;
      marker = mk_str(pending_msg, strlen(pending_msg));
    } else { x = pending_exn; marker = V_UNIT; }
    g_fsp = h->fsp; g_fp = h->fp; g_self = h->self; g_unw = h->dd;
    h->sp[0] = marker; h->sp[1] = x;
    return h->lbl;
  }
}

/* ---------------------------------------------------------------- efektler (lifler)
   Her lif kendi değer/çerçeve/işleyici yığınına sahiptir; bağlam geçişi küresel yığın göstergelerini değiştirir.
   Lifin içinde doğrudan C çağrıları kapalıdır (dd = ATAC_DD_MAX), bu yüzden süreklilik yalnızca açık yığınlardadır. */
static void *map_region(size_t bytes);
static Val fwd(Val v);
typedef struct { Val *stk, *stk_end; Frame *fr, *fr_end; Handler *hs; size_t nhs, caphs; Val *top; Frame *ftop; } Ctx;
typedef struct FiberS {
  int id, state; /* 0 etkin (zincirde), 1 askıda, 2 bitti */
  Ctx ctx;       /* askıdayken kendi bağlamı */
  Ctx pctx;      /* etkinken çağıranın bağlamı */
  Val *s_fp; Frame *s_fsp;  /* askı noktası (perform çağrısının çerçevesi) */
  Val *p_fp; Frame *p_fsp;  /* sonucun döneceği yer (run_raw/continue_raw çağrısı) */
  void *pfiber;
  Val retc, h;
} Fiber;
#define fibers ((Fiber **)D->fibtab)
static void ctx_save(Ctx *c, Val *top, Frame *ftop) {
  c->stk = STK; c->stk_end = STK_END; c->fr = FR; c->fr_end = FR_END; c->hs = D->hs; c->nhs = hs_n; c->caphs = D->caphs;
  c->top = top; c->ftop = ftop;
}
static void ctx_load(const Ctx *c) {
  STK = c->stk; STK_END = c->stk_end; FR = c->fr; FR_END = c->fr_end; D->hs = c->hs; hs_n = c->nhs; D->caphs = c->caphs;
}
static uint64_t eff_enter(Val f, Val a, Val *cfp, Frame *cfsp) {
  if (!IS_CLOS(f) || CODEINFO[CLOS_CID(f)].np != 1) { rt_fail("iç hata: etki işleyicisi tek parametreli işlev olmalı"); g_fp = cfp; g_fsp = cfsp; return do_raise(); }
  cfp[0] = a; g_fp = cfp; g_fsp = cfsp; g_self = f;
  return ((uint64_t)CLOS_CID(f)) << 32;
}
static uint64_t eff_ret_to(Val *cfp, Frame *cfsp, Val v) {
  Frame *f; cfp[0] = v; f = cfsp - 1;
  g_fp = f->fp; g_self = f->self; g_fsp = f;
  return f->ret;
}
static void fiber_free(Fiber *F) {
  munmap(F->ctx.stk, (size_t)(F->ctx.stk_end + 64 - F->ctx.stk) * sizeof(Val));
  munmap(F->ctx.fr, (size_t)(F->ctx.fr_end + 4 - F->ctx.fr) * sizeof(Frame));
  free(F->ctx.hs);
  fibers[F->id] = NULL;
  free(F);
}
#define FIB_STK ((size_t)1 << 20)
#define FIB_FR ((size_t)1 << 18)
static uint64_t eff_run(Val body, Val retc, Val h) {
  Fiber *F = calloc(1, sizeof(Fiber));
  if (D->nfib == D->capfib) { D->capfib = D->capfib ? D->capfib * 2 : 64; D->fibtab = realloc(D->fibtab, D->capfib * sizeof(Fiber *)); }
  F->id = (int)D->nfib; fibers[D->nfib++] = F;
  F->retc = retc; F->h = h; F->p_fp = g_fp; F->p_fsp = g_fsp; F->pfiber = (void *)g_cur_fiber; F->state = 0;
  ctx_save(&F->pctx, g_fp + 1, g_fsp);
  STK = map_region(FIB_STK * sizeof(Val)); STK_END = STK + FIB_STK - 64;
  FR = map_region(FIB_FR * sizeof(Frame)); FR_END = FR + FIB_FR - 4;
  D->hs = NULL; hs_n = D->caphs = 0;
  ctx_save(&F->ctx, STK, FR);
  g_cur_fiber = F;
  FR[0].fp = STK; FR[0].self = V_UNIT; FR[0].ret = ((uint64_t)EFFEND_CID) << 32;
  return eff_enter(body, V_UNIT, STK, FR + 1);
}
static uint64_t eff_perform(Val payload) {
  Fiber *F = g_cur_fiber;
  if (!F) { rt_fail("Failure: Effect.Unhandled"); return do_raise(); }
  F->s_fp = g_fp; F->s_fsp = g_fsp; F->state = 1;
  ctx_save(&F->ctx, g_fp + 1, g_fsp);
  ctx_load(&F->pctx);
  g_cur_fiber = (Fiber *)F->pfiber;
  Val pair[2] = { payload, INT((int64_t)F->id) };
  Val tup = mk_tuple(2, pair);
  return eff_enter(F->h, tup, F->p_fp, F->p_fsp);
}
static uint64_t eff_continue(Val k, Val mode, Val v) {
  int64_t id = IS_INT(k) ? TO_INT(k) : -1;
  Fiber *F = (id >= 0 && (size_t)id < D->nfib) ? fibers[id] : NULL;
  if (!F || F->state != 1) { rt_fail("Failure: Effect.Continuation_already_resumed"); return do_raise(); }
  F->p_fp = g_fp; F->p_fsp = g_fsp; F->pfiber = (void *)g_cur_fiber; F->state = 0;
  ctx_save(&F->pctx, g_fp + 1, g_fsp);
  ctx_load(&F->ctx);
  g_cur_fiber = F;
  if (TO_INT(mode) == 0) return eff_ret_to(F->s_fp, F->s_fsp, v);
  free(pending_msg); pending_msg = NULL; pending_exn = v;
  g_fp = F->s_fp; g_fsp = F->s_fsp;
  return do_raise();
}
/* lif bitti: gövde değeri STK[0]'da; retc(değer) çağıranın bağlamında çalışır */
static uint64_t eff_end(void) {
  Fiber *F = g_cur_fiber; Val v = STK[0];
  Val retc = F->retc; Val *pfp = F->p_fp; Frame *pfsp = F->p_fsp;
  ctx_save(&F->ctx, STK, FR);
  ctx_load(&F->pctx);
  g_cur_fiber = (Fiber *)F->pfiber;
  fiber_free(F);
  return eff_enter(retc, v, pfp, pfsp);
}
/* yakalanmamış istisna lifin dışına taşar: lifi bırak, çağıranın bağlamına geç */
static void eff_abort(void) {
  Fiber *F = g_cur_fiber;
  /* lifin kendi bağlamı şu an küresel; yığınları serbest bırakmak için ctx'e kaydet */
  ctx_save(&F->ctx, STK, FR);
  ctx_load(&F->pctx);
  g_cur_fiber = (Fiber *)F->pfiber;
  g_fp = F->p_fp; g_fsp = F->p_fsp;
  fiber_free(F);
}
static uint64_t eff_go(void) {
  switch (g_eff_kind) {
  case 1: return eff_run(g_eff_a[0], g_eff_a[1], g_eff_a[2]);
  case 2: return eff_perform(g_eff_a[0]);
  default: return eff_continue(g_eff_a[0], g_eff_a[1], g_eff_a[2]);
  }
}
static void eff_gc_roots(void) {
  for (size_t i = 0; i < D->nfib; i++) {
    Fiber *F = fibers[i];
    if (!F) continue;
    F->retc = fwd(F->retc); F->h = fwd(F->h);
    const Ctx *c = F->state == 1 ? &F->ctx : &F->pctx;
    for (Val *p = c->stk; p < c->top; p++) *p = fwd(*p);
    for (Frame *f = c->fr; f < c->ftop; f++) f->self = fwd(f->self);
    for (size_t j = 0; j < c->nhs; j++) c->hs[j].self = fwd(c->hs[j].self);
  }
}
