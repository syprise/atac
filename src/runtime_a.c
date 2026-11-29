/* Atac yerel kod çalışma zamanı, bölüm A: değer gösterimi, nesne düzeni, ayırıcı, makrolar.
   Üretilen C dosyasında: A, üretilen tablolar, B (yerleşikler, GC, gösterim), üretilen VM işlevi. */
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <math.h>
#include <errno.h>
#include <time.h>
#include <sys/mman.h>
#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif
#ifndef MAP_NORESERVE
#define MAP_NORESERVE 0
#endif
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>
#include <termios.h>
#include <sys/ioctl.h>
#include <poll.h>
#include <signal.h>
/* Çok alanlı (gerçek paralel) mod: yalnızca üretilen C 'ATAC_MT' tanımlıysa (program Domain.spawn kullanıyorsa; emit_c bunu en başa yazar).
   Tek alanlı programlarda D sıradan bir küresel olarak kalır (TLS erişimi sıcak yolda %25-35 yavaşlatır: macOS ölçümü). */
#ifdef ATAC_MT
#include <pthread.h>
#include <sched.h>
#define TLS __thread
#define GCFLAG_T _Atomic int
#else
#define TLS
#define GCFLAG_T volatile int
#endif

typedef uint64_t Val;
typedef struct { uint64_t h; Val w[]; } Obj;

#define LIKELY(x) __builtin_expect(!!(x), 1)
#define UNLIKELY(x) __builtin_expect(!!(x), 0)

/* Değer gösterimi (64 bit sözcük):
     ...1          63 bitlik tamsayı (OCaml int ile aynı sarma davranışı)
     ..000         yığın/statik nesne göstericisi (0 = yok)
     (k<<3)|010    özel: 0 false, 1 true, 2 unit
     (c<<3)|100    char (Unicode kod noktası)
     (ci<<3)|110   argümansız yapıcı (ConInfo indeksi ci) */
#define INT(n) ((((Val)(int64_t)(n)) << 1) | 1)
#define TO_INT(v) (((int64_t)(v)) >> 1)
#define IS_INT(v) ((v) & 1)
#define V_FALSE ((Val)2)
#define V_TRUE ((Val)10)
#define V_UNIT ((Val)18)
#define BOOL(b) ((b) ? V_TRUE : V_FALSE)
#define CHAR(c) ((((Val)(c)) << 3) | 4)
#define IS_CHAR(v) (((v) & 7) == 4)
#define CHAR_CP(v) ((int64_t)((v) >> 3))
#define NULLCON(ci) ((((Val)(ci)) << 3) | 6)
#define IS_NULLCON(v) (((v) & 7) == 6)
#define IS_SPEC(v) (((v) & 7) == 2)
#define IS_PTR(v) ((((v) & 7) == 0) && (v) != 0)

/* Nesne başlığı: kind(8, bit7 = statik) | aux(24) << 8 | yük sözcük sayısı << 32 */
enum { K_FLOAT = 1, K_STR, K_CON, K_CONFN, K_TUPLE, K_RECORD, K_REF, K_CLOS, K_PRIM, K_FWD = 0x7f };
#define H_STATIC 0x80
#define MKH(k, aux, n) ((uint64_t)(k) | ((uint64_t)(aux) << 8) | ((uint64_t)(n) << 32))
#define OBJ(v) ((Obj *)(v))
#define KIND(v) ((int)(OBJ(v)->h & 0x7f))
#define HSIZE(h) ((size_t)((h) >> 32))
#define HAUX(h) ((int)(((h) >> 8) & 0xffffff))
#define IS_KIND(v, k) (IS_PTR(v) && KIND(v) == (k))

typedef struct { const char *name; int tag; } ConInfo;
typedef struct { Val *fp; Val self; uint64_t ret; } Frame;
typedef struct { Frame *fsp; Val *sp; Val *fp; Val self; uint64_t lbl; int dd; } Handler;

#define CON_CI(v) (IS_NULLCON(v) ? (int)((v) >> 3) : (int)TO_INT(OBJ(v)->w[0]))
#define CON_TAG(v) (IS_NULLCON(v) ? CITAB[(v) >> 3].tag : HAUX(OBJ(v)->h))
#define CON_ARG(v) (OBJ(v)->w[1])
#define TUP(v, i) (OBJ(v)->w[i])
#define REC_F(v, i) (OBJ(v)->w[1 + (i)])
#define REF_V(v) (OBJ(v)->w[0])
#define IS_CLOS(v) IS_KIND(v, K_CLOS)
#define CLOS_CID(v) ((int)TO_INT(OBJ(v)->w[0]))
#define STR_LEN(v) ((size_t)OBJ(v)->w[0])
#define STR_PTR(v) ((char *)&OBJ(v)->w[1])

static inline double FLT(Val v) { double d; memcpy(&d, &OBJ(v)->w[0], 8); return d; }

/* ---- alan (domain) durumu ----
   Çalışma zamanının değişen küresel durumu 'alan' (Dom) başına bir yapıdadır; D her zaman yürütülen alanı gösterir
   (şimdilik tek alan: dom_main; çok alanlı çalışmada D iş parçacığına bağlı olacaktır).
   Alan başına: değer/çerçeve/işleyici yığınları (stk, fr, hs), yürütme göstergeleri (fp, fsp, self, unw), bekleyen istisna
   (pmsg/pexn), ayırıcı bölgesi (hp/hlim/chunks, alloc_since, gcflag: alan yığıtı yerel ayırma tamponu), efekt (lif) tablosu
   ve ilkel-efekt geçici alanları. Paylaşımlı: genel tablo G/NG, statik nesneler, sabit tablolar (CITAB, FN, ...), argv, tty,
   ayar sabitleri (gc_threshold). Eski küresel adlar, üretilen kodun kullandığı yerlerde D alanlarına eşleyen makrolardır. */
typedef struct { Val *base; size_t cap; size_t used; } Chunk;
typedef struct Dom {
  /* yürütme */
  Val *fp; Frame *fsp; Val self;
  int unw;                       /* istisna çözülürken hedef doğrudan-çağrı düzeyi */
  void *cur_fiber;               /* etkin lif (NULL: ana yığın) */
  /* yığınlar (etkin bağlam) */
  Val *stk, *stk_end; Frame *fr, *fr_end; Handler *hs; size_t nhs, caphs;
  /* ayırıcı bölgesi */
  Val *hp, *hlim; Chunk *chunks; size_t nchunks, capchunks; size_t alloc_since;
  GCFLAG_T gcflag;               /* GC isteği (güvenli noktada işlenir); çok alanlıda atomik: başka alan da kurar */
  /* hata durumu */
  char *pmsg;                    /* != NULL: Runtime_error mesajı */
  Val pexn;                      /* pmsg == NULL ise Atac_raise değeri */
  /* efekt */
  int eff_kind; Val eff_a[3];
  void **fibtab; /* Fiber * tablosu */ size_t nfib, capfib;
  /* GC güvenli noktasında kaydedilen yığın tepeleri (başka alan GC yaparken kök taraması için) */
  Val *gc_sp; Frame *gc_fsp;
  int id;
  /* çok alanlı çalışma (ATAC_MT) */
  int state;                     /* DS_FREE / DS_NEW / DS_RUN / DS_DONE */
  int joined;                    /* sonuç alındı: sonraki GC'de yuva serbest kalır */
  int force_gc;                  /* GC isteği gerçek (bayat bayrak değil) */
  int64_t uid;                   /* tutaç kimliği (yuva yeniden kullanılsa da benzersiz) */
  Val init_fn, result, dls;      /* GC kökleri: başlangıç kapanışı, sonuç, alan-yerel depo (0: boş) */
  size_t stk_words, fr_words;    /* alan yığınlarının boyutu (munmap için) */
#ifdef ATAC_MT
  pthread_t thr;
#endif
} Dom;
enum { DS_FREE = 0, DS_NEW, DS_RUN, DS_DONE };
#define G_NOUNW 0x7fffffff
static Dom dom_main = { .unw = G_NOUNW, .state = DS_RUN };
#ifdef ATAC_MT
static TLS Dom *D; /* rt_init ana iş parçacığında D = &dom_main kurar; TLS ilklendiricisinde yeniden konumlandırma gerekmesin */
#else
static Dom *D = &dom_main;
#endif
#define MAX_DOMS 64
static Dom *doms[MAX_DOMS] = { &dom_main };
static int ndoms = 1;
/* üretilen kodun kullandığı eski küresel adlar */
#define g_fp (D->fp)
#define g_fsp (D->fsp)
#define g_self (D->self)
#define g_unw (D->unw)
#define g_cur_fiber (D->cur_fiber)
#define STK (D->stk)
#define STK_END (D->stk_end)
#define FR (D->fr)
#define FR_END (D->fr_end)
#define hs_n (D->nhs)
#define gc_flag (D->gcflag)
/* ayarlar (GC sınaması için -DATAC_GC_MIN=1 -DATAC_CHUNK_WORDS=64 ile derlenebilir) */
#ifndef ATAC_CHUNK_WORDS
#define ATAC_CHUNK_WORDS (1 << 18)
#endif
#ifndef ATAC_GC_MIN
#define ATAC_GC_MIN (64u << 20)
#endif
static size_t gc_threshold = ATAC_GC_MIN;
static volatile int g_intr; /* REPL: Ctrl-C geldi (gc_flag ile birlikte kurulur; güvenli noktada Failure "\001break" fırlatılır) */
static void heap_more(size_t nw);

static inline Obj *alloc_words(size_t nw) {
  Dom *d = D;
  if (UNLIKELY(d->hp + nw > d->hlim)) heap_more(nw);
  Obj *o = (Obj *)d->hp;
  d->hp += nw;
  return o;
}

static inline Val mk_float(double d) {
  Obj *o = alloc_words(2);
  o->h = MKH(K_FLOAT, 0, 1);
  memcpy(&o->w[0], &d, 8);
  return (Val)o;
}
static inline Val mk_tuple(size_t n, const Val *src) {
  Obj *o = alloc_words(n + 1);
  o->h = MKH(K_TUPLE, 0, n);
  for (size_t i = 0; i < n; i++) o->w[i] = src[i];
  return (Val)o;
}
static inline Val mk_ref(Val v) {
  Obj *o = alloc_words(2);
  o->h = MKH(K_REF, 0, 1);
  o->w[0] = v;
  return (Val)o;
}
static inline Obj *mk_clos_raw(int cid, size_t ncap) {
  Obj *o = alloc_words(ncap + 2);
  o->h = MKH(K_CLOS, 0, ncap + 1);
  o->w[0] = INT(cid);
  return o;
}
static inline Val mk_str_uninit(size_t n) {
  size_t pw = 1 + (n + 8) / 8;
  Obj *o = alloc_words(pw + 1);
  o->h = MKH(K_STR, 0, pw);
  o->w[0] = n;
  o->w[pw - 1] = 0; /* dolgu ve kapanış NUL */
  return (Val)o;
}
static inline Val mk_str(const char *p, size_t n) {
  Val v = mk_str_uninit(n);
  memcpy(STR_PTR(v), p, n);
  STR_PTR(v)[n] = 0;
  return v;
}

/* ---- hata durumu ---- */
#define pending_msg (D->pmsg)
#define pending_exn (D->pexn)

static Val rt_fail(const char *m) {
  free(pending_msg);
  pending_msg = strdup(m);
  return 0;
}
static Val rt_fail2(const char *pre, const char *s, size_t n) {
  size_t lp = strlen(pre);
  char *b = malloc(lp + n + 1);
  memcpy(b, pre, lp);
  memcpy(b + lp, s, n);
  b[lp + n] = 0;
  free(pending_msg);
  pending_msg = b;
  return 0;
}

/* ---- yığınlar ---- */
#define STK_MAX ((size_t)1 << 27)
#define FR_MAX ((size_t)1 << 25)
static Val *G; /* paylaşımlı genel tablo */
static size_t NG;

/* ---- VM makroları (üretilen işlev içinde kullanılır) ---- */
#define S(k) fp[k]
#define ENV(k) (OBJ(self)->w[1 + (k)])
#define V_EFF ((Val)2)
/* Doğrudan C çağrısı: bilinen (üst düzey) işlevlere yapılan tam uygulamalar C çağrısı olur; her kod işlevi kendi düzeyini
   (dd = iç içe doğrudan çağrı sayısı) parametre olarak alır, dd ATAC_DD_MAX'a ulaşınca çağrı dağıtıcıya geri düşer (C yığını
   taşmaz). Dönüş belirteci DIRECT_CID çerçevesidir (kod işlevi onu C dönüş değeri olarak verir, çağıran sürdürür).
   İşleyiciler kurulduğu düzeyi saklar; istisna g_unw'ye o düzeyi yazar, daha derindeki drive() döngüleri g_unw < L görüp
   C yığınını çözer, düzeyi eşleşen döngü işleyiciye gider. */
#ifndef ATAC_DD_MAX
#define ATAC_DD_MAX 2000
#endif
#define RT(c, e) ((((uint64_t)(c)) << 32) | (uint64_t)(e))
#define PUSH_FRAME(c, e) do { \
    if (UNLIKELY(fsp >= FR_END)) goto L_stackovf; \
    fsp->ret = RT(c, e); fsp->fp = fp; fsp->self = self; fsp++; } while (0)
#define PUSH_DFRAME(s) do { \
    if (UNLIKELY(fsp >= FR_END)) goto L_stackovf; \
    fsp->ret = RT(DIRECT_CID, 0); fsp->self = (s); fsp++; } while (0)
#define RETURN_TO(c) do { g_fp = fp; g_fsp = fsp; g_self = self; return ((uint64_t)(c)) << 32; } while (0)
#define GOTO_CODE(c, me) do { int c_ = (c); if (c_ == (me)) goto E; RETURN_TO(c_); } while (0)

/* yerleşik listesi (PID_* sabitleri üretilen sabitlerde kullanılır) */
#define PRIMS(X) \
  X(add, "+", 2) X(sub, "-", 2) X(mul, "*", 2) X(div, "/", 2) X(mod, "mod", 2) X(neg, "~-", 1) \
  X(fadd, "+.", 2) X(fsub, "-.", 2) X(fmul, "*.", 2) X(fdiv, "/.", 2) X(fneg, "~-.", 1) X(sqrt, "sqrt", 1) \
  X(cat, "++", 2) X(eq, "=", 2) X(ne, "<>", 2) X(lt, "<", 2) X(gt, ">", 2) X(le, "<=", 2) X(ge, ">=", 2) \
  X(compare, "compare", 2) X(not, "not", 1) X(print_string, "print_string", 1) X(print_endline, "print_endline", 1) \
  X(print_int, "print_int", 1) X(print_float, "print_float", 1) X(print_newline, "print_newline", 1) \
  X(string_of_int, "string_of_int", 1) X(string_of_float, "string_of_float", 1) X(int_of_string, "int_of_string", 1) \
  X(float_of_int, "float_of_int", 1) X(int_of_float, "int_of_float", 1) X(char_code, "Char.code", 1) \
  X(char_chr, "Char.chr", 1) X(char_to_string, "Char.to_string", 1) X(print_char, "print_char", 1) \
  X(str_get, "String.get", 2) X(str_make, "String.make", 2) X(str_length, "String.length", 1) \
  X(str_sub, "String.sub", 3) X(str_concat, "String.concat", 2) X(float_of_string, "float_of_string", 1) \
  X(read_file, "read_file", 1) X(sys_args, "Sys.args", 1) X(str_to_list, "String.to_list", 1) \
  X(str_of_list, "String.of_list", 1) X(ref, "ref", 1) X(deref, "!", 1) X(assign, ":=", 2) X(raise, "raise", 1) \
  X(failwith, "failwith", 1) X(exit, "exit", 1) \
  X(write_file, "write_file", 2) X(obj_magic, "Obj.magic", 1) X(sys_command, "Sys.command", 1) \
  X(floor, "floor", 1) X(ceil, "ceil", 1) X(sin, "sin", 1) X(cos, "cos", 1) X(tan, "tan", 1) X(atan, "atan", 1) X(atan2, "atan2", 2) X(exp, "exp", 1) X(log, "log", 1) X(pow, "**", 2) X(land, "land", 2) X(lor, "lor", 2) X(lxor, "lxor", 2) X(lsl, "lsl", 2) X(lsr, "lsr", 2) X(asr, "asr", 2) X(input_line, "input_line_raw", 1) \
  X(arr_make, "Array.make", 2) X(arr_length, "Array.length", 1) X(arr_get, "Array.get", 2) X(arr_set, "Array.set", 3) X(hash, "Hashtbl.hash", 1) X(fmt_int, "Printf.format_int", 2) X(fmt_float, "Printf.format_float", 2) X(str_byte_length, "String.byte_length", 1) X(prerr_string, "prerr_string", 1) X(sys_time, "Sys.time", 1) X(sys_getenv_list, "Sys.getenv_list", 1) X(tty_isatty, "Tty.isatty", 1) X(tty_raw, "Tty.raw", 1) X(tty_read_byte, "Tty.read_byte", 1) X(tty_byte_ready, "Tty.byte_ready", 1) X(tty_width, "Tty.width", 1) X(sys_time_of_day, "Sys.time_of_day", 1) X(effect_run_raw, "Effect.run_raw", 3) X(effect_perform_raw, "Effect.perform_raw", 1) X(effect_continue_raw, "Effect.continue_raw", 3) \
  X(domain_native, "Domain.native", 1) X(domain_spawn_raw, "Domain.spawn_raw", 1) X(domain_poll_raw, "Domain.poll_raw", 1) X(domain_take_raw, "Domain.take_raw", 1) X(domain_relax_raw, "Domain.relax_raw", 1) X(domain_dls_get, "Domain.dls_get", 1) X(domain_dls_set, "Domain.dls_set", 1) X(atomic_load_raw, "Atomic.load_raw", 1) X(atomic_store_raw, "Atomic.store_raw", 2) X(atomic_cas_raw, "Atomic.cas_raw", 3)

enum {
#define X(id, n, ar) PID_##id,
  PRIMS(X)
#undef X
  PID_COUNT
};
