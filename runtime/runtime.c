/*
  Copyright 2026 Jarl K. Holta

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.

  ---

  What a compiled Express program needs at run time. LLVM's clang compiles it to
  bitcode, which is linked into the program's own module (compiler/xpr.llvm.pas),
  so that it is optimized together with it.

    xr_   called by the code that the compiler writes
    xn_   the natives, called by name from Express: xn_X(params, result). params
          are the addresses of the arguments. They give 1 when they raised.
    xm_   the program: what the compiler has written for this file

  Values
    string    chars, then a 0. In front of them: what kind (codepage, bytes of a
              char), refcount, length. A count below 0 is that of a constant.
    array     items. In front of them: refcount, last index.
    object    fields. In front of them: class, refcount, size of it all (or the
              place in the list of objects that may form a cycle).
  An empty string or array is nil. Both are laid out as those of Free Pascal, so
  a host that is compiled with it can share them with the program.

  It uses Windows and its C library (ucrtbase.dll), no headers and no import
  libraries of either: those come with Visual Studio only. See windows.def.
*/
#include <stdint.h>
#include <stddef.h>
#include <stdarg.h>
#include <float.h>

typedef int64_t  i64;
typedef uint64_t u64;
typedef uint8_t  u8;

#define COLD     __attribute__((noinline, cold))
#define INLINE   static inline __attribute__((always_inline))
#define UNLIKELY(x) __builtin_expect(!!(x), 0)

/* ---- Windows ---------------------------------------------------------- */

typedef void *HANDLE;
typedef struct { void *a[5]; } CRITICAL_SECTION;
typedef struct { uint32_t low, high; } FILETIME;
typedef struct { uint16_t year, month, weekday, day, hour, minute, second, ms; } SYSTEMTIME;

void    *GetStdHandle(uint32_t);
int      WriteFile(HANDLE, const void *, uint32_t, uint32_t *, void *);
int      ReadFile(HANDLE, void *, uint32_t, uint32_t *, void *);
HANDLE   CreateFileW(const uint16_t *, uint32_t, uint32_t, void *, uint32_t, uint32_t, HANDLE);
int      CloseHandle(HANDLE);
int      GetFileSizeEx(HANDLE, i64 *);
uint32_t GetFileAttributesW(const uint16_t *);
int      DeleteFileW(const uint16_t *);
uint32_t GetFileType(HANDLE);
int      SetConsoleOutputCP(uint32_t);
void     ExitProcess(uint32_t);
uint32_t TlsAlloc(void);
int      TlsFree(uint32_t);
void    *TlsGetValue(uint32_t);
int      TlsSetValue(uint32_t, void *);
HANDLE   CreateThread(void *, size_t, uint32_t (*)(void *), void *, uint32_t, uint32_t *);
uint32_t WaitForSingleObject(HANDLE, uint32_t);
uint32_t SuspendThread(HANDLE);
uint32_t ResumeThread(HANDLE);
uint32_t GetCurrentThreadId(void);
void     Sleep(uint32_t);
u64      GetTickCount64(void);
int      QueryPerformanceCounter(i64 *);
int      QueryPerformanceFrequency(i64 *);
void     GetLocalTime(SYSTEMTIME *);
void     InitializeCriticalSection(CRITICAL_SECTION *);
void     EnterCriticalSection(CRITICAL_SECTION *);
void     LeaveCriticalSection(CRITICAL_SECTION *);
void     DeleteCriticalSection(CRITICAL_SECTION *);
HANDLE   LoadLibraryW(const uint16_t *);
void     RaiseException(uint32_t, uint32_t, uint32_t, const u64 *);
int      SetThreadStackGuarantee(uint32_t *);
int      FreeLibrary(HANDLE);
void    *GetProcAddress(HANDLE, const char *);
void    *VirtualAlloc(void *, size_t, uint32_t, uint32_t);
int      VirtualProtect(void *, size_t, uint32_t, uint32_t *);
uint32_t GetLastError(void);
int      FlushInstructionCache(HANDLE, const void *, size_t);
uint16_t *GetCommandLineW(void);
uint32_t GetEnvironmentVariableW(const uint16_t *, uint16_t *, uint32_t);
uint32_t GetCurrentDirectoryW(uint32_t, uint16_t *);
uint32_t GetFullPathNameW(const uint16_t *, uint32_t, uint16_t *, uint16_t **);
int      MoveFileExW(const uint16_t *, const uint16_t *, uint32_t);
int      CreateDirectoryW(const uint16_t *, void *);
int      GetFileTime(HANDLE, FILETIME *, FILETIME *, FILETIME *);
uint32_t GetCurrentProcessId(void);
HANDLE   FindFirstFileW(const uint16_t *, void *);
int      FindClose(HANDLE);
int      CreateProcessW(const uint16_t *, uint16_t *, void *, void *, int, uint32_t, void *, const uint16_t *, void *, void *);
int      GetExitCodeProcess(HANDLE, uint32_t *);
uint32_t GetModuleFileNameW(HANDLE, uint16_t *, uint32_t);
void    *SetUnhandledExceptionFilter(int32_t (*)(void *));
uint16_t RtlCaptureStackBackTrace(uint32_t, uint32_t, void **, uint32_t *);
void    *GetModuleHandleW(const uint16_t *);

/* ---- the C library ---------------------------------------------------- */

void  *malloc(size_t);
void  *calloc(size_t, size_t);
void  *realloc(void *, size_t);
void   free(void *);
void  *memcpy(void *, const void *, size_t);
void  *memmove(void *, const void *, size_t);
void  *memset(void *, int, size_t);
int    memcmp(const void *, const void *, size_t);
size_t strlen(const char *);
double strtod(const char *, char **);
double sin(double), cos(double), tan(double), asin(double), acos(double), atan(double), atan2(double, double);
double exp(double), log(double), sqrt(double), pow(double, double), fmod(double, double), floor(double), ceil(double), rint(double), trunc(double);
int    __stdio_common_vsprintf(u64 options, char *buffer, size_t size, const char *format, void *locale, va_list args);

static int print(char *Buffer, size_t Size, const char *Format, ...) {
  va_list args;
  va_start(args, Format);
  // 2: as C99, the length when it does not fit
  int n = __stdio_common_vsprintf(2, Buffer, Size, Format, NULL, args);
  va_end(args);
  return n;
}

/* ---- the program ------------------------------------------------------ */

// What a variable of a routine type holds is its code, as the program calls it. That
// takes its arguments in registers, by their types. The runtime calls the function's
// thunk (see entry_of), which takes the addresses of them all, that of the result
// first. It gives 1 when it raised.
typedef const void *Routine;
typedef int (*Thunk)(void **args, i64 n, void **refs);

typedef struct {
  i64     Offset;
  int32_t Kind;      // of its reference (KIND_), 0 for a static array
  int32_t ClassID;
  i64     Count, ItemSize;
  int32_t ItemFirst, ItemLast;
} Field;

typedef struct {
  int32_t ParentID, SelfID;
  const char *Name;
  int32_t FieldCount, HasCycles;
  const Field *Fields;
  Routine Free;
} Class;

// A place in the source: file (14 bits), function (18), line + 1 (20), column (12).
// 0 is none
typedef u64 Location;

typedef struct { i64 Size, Kind; } Param;
typedef struct { Routine Func; Thunk Call; i64 Count; const Param *Params; /* if it starts threads */ } Entry;

enum { KIND_STRING = 1, KIND_USTRING = 2, KIND_ARRAY = 3, KIND_CLASS = 4 };

extern const char  *const xm_files[];
extern const char  *const xm_functions[];
extern const Class *const xm_classes;
extern const i64          xm_class_count;
extern const Entry *const xm_entries;
extern const i64          xm_entry_count;
void xm_init(void);
int  xm_main(void);

/* ---- the stack --------------------------------------------------------- */

// The program does not test how much is left. Windows stops it when only STACK_KEPT
// is, which is for the handlers. That must not happen in Windows' own code, or while
// a lock is held: what may take a while asks for STACK_ROOM more before it starts.
#define STACK_KEPT (96 << 10)
#define STACK_ROOM (64 << 10)

INLINE char *stack_end(void) { return *(char *__attribute__((address_space(256))) *)0x1478; } // gs: the thread's block
INLINE char *stack_here(void) { char *p; __asm__("movq %%rsp, %0" : "=r"(p)); return p; }
static void  stack_is_low(void);
INLINE void  stack_check(void) { if (UNLIKELY(stack_here() < stack_end() + STACK_KEPT + STACK_ROOM)) stack_is_low(); }

/* ---- what a thread has ------------------------------------------------- */

// As ENativeErrorKind in xpr.types.pas
enum { E_GENERIC, E_DIV, E_ACCESS, E_CAST, E_OVERFLOW, E_STACK, E_MEMORY, E_CONVERT, E_ABSTRACT, E_RANGE, E_COUNT };

#define TRACE_MAX 32

typedef struct {
  void   *Current;                  // the exception, with a reference
  char   *Plain;                    // the text of an error that there is no class for yet
  void   *CallbackError;            // of a callback: raised when the C code returns
  void   *Dying;                    // objects to free, linked through their refcounts
  int32_t Releasing;
  int32_t Halting;                  // 1: Halt, 2: stopped by the host, which skips finally blocks too
  int32_t StopMe;                   // xr_stop_thread asks for it
  int32_t NoPause;                  // it runs a call that the host makes meanwhile
  int32_t Depth;                    // of calls into the program
  int32_t Fault;                    // what stopped it last, an E_
  int32_t OfRoutine;                // that was a call of nil
  uint32_t FaultCode;               // of Windows, for E_GENERIC
  int32_t Deep;                     // the stack was full: handlers may use what is kept of it
  int32_t TraceCount;
  Location Trace[TRACE_MAX]; // where the current exception came by
} Thread;

int xr_callback_error;              // how many threads have one

static uint32_t         TlsSlot;
static int              Multi;      // there are, or were, more threads than one
static void            *Templates[E_COUNT];
static CRITICAL_SECTION Lock;       // of the cycle heap, and all that is rare
static int              ThreadsInside;
static int              ExitCode;
static int              KeepTemplates;

COLD static Thread *new_thread_state(void) {
  static int Threads;
  if (__atomic_add_fetch(&Threads, 1, __ATOMIC_SEQ_CST) > 1) Multi = 1;
  Thread *t = calloc(1, sizeof(Thread));
  TlsSetValue(TlsSlot, t);
  uint32_t Size = STACK_KEPT;
  SetThreadStackGuarantee(&Size);
  return t;
}

static Thread *self(void) {
  Thread *t = TlsGetValue(TlsSlot);
  if (UNLIKELY(!t)) t = new_thread_state();
  return t;
}

/* ---- memory ------------------------------------------------------------ */

// A block is given some room to grow, which is known from the size alone, so that
// text and arrays that grow by a bit at a time are not copied each time
INLINE size_t room(size_t Size) {
  if (Size <= 128) return (Size + 15) & ~(size_t)15;
  size_t Step = (size_t)1 << (60 - __builtin_clzll(Size)); // an eighth of it, or less
  if (Step < 16) Step = 16;
  return (Size + Step - 1) & ~(Step - 1);
}

COLD static void no_memory(void) {
  static const char Text[] = "Out of memory\r\n";
  uint32_t n;
  WriteFile(GetStdHandle((uint32_t)-11), Text, sizeof(Text) - 1, &n, NULL);
  ExitProcess(203);
}

// The memory manager of a host that shares text and arrays with the program. In a
// program of its own these are nil for good, and the C library is called.
typedef struct {
  void *(*Get)(size_t);
  void *(*Zero)(size_t);
  void *(*Resize)(void *, size_t);
  void  (*Free)(void *);
} Memory;
Memory xr_memory;

INLINE void *mem_get_now(size_t Size) {
  void *p = xr_memory.Get ? xr_memory.Get(room(Size)) : malloc(room(Size));
  if (UNLIKELY(!p)) no_memory();
  return p;
}

INLINE void *mem_zero_now(size_t Size) {
  void *p = xr_memory.Zero ? xr_memory.Zero(room(Size)) : calloc(1, room(Size));
  if (UNLIKELY(!p)) no_memory();
  return p;
}

INLINE void *mem_resize_now(void *p, size_t Size) {
  size_t n = Size ? room(Size) : 16; // of 0 bytes, realloc frees it
  p = xr_memory.Resize ? xr_memory.Resize(p, n) : realloc(p, n);
  if (UNLIKELY(!p)) no_memory();
  return p;
}

// _now: with a lock held, or for an error
INLINE void *mem_get(size_t Size)              { stack_check(); return mem_get_now(Size); }
INLINE void *mem_zero(size_t Size)             { stack_check(); return mem_zero_now(Size); }
INLINE void *mem_resize(void *p, size_t Size)  { stack_check(); return mem_resize_now(p, Size); }

INLINE void mem_free(void *p) {
  if (xr_memory.Free) xr_memory.Free(p); else free(p);
}

/* ---- counted values ---------------------------------------------------- */

#define COUNT(p) (((i64 *)(p))[-2])
#define LEN(p)   (((i64 *)(p))[-1]) // of text. An array has its last index there
#define CLASS(p) (((i64 *)(p))[-3])
#define HEADER      24              // of an object
#define TEXT_HEADER 24
#define ARR_HEADER  16
#define ANSI_TEXT   0x00010000      // codepage: the system's; 1 byte
#define WIDE_TEXT   0x000204B0      // UTF-16; 2 bytes

INLINE i64 count_up(void *p) {
  if (UNLIKELY(Multi)) return __atomic_add_fetch(&COUNT(p), 1, __ATOMIC_SEQ_CST);
  return ++COUNT(p);
}

INLINE i64 count_down(void *p) {
  if (UNLIKELY(Multi)) return __atomic_sub_fetch(&COUNT(p), 1, __ATOMIC_SEQ_CST);
  return --COUNT(p);
}

INLINE void keep(void *p) { // text and arrays
  if (p && COUNT(p) > 0) count_up(p);
}

INLINE void drop(void *p) { // text
  if (p && COUNT(p) > 0 && count_down(p) == 0) mem_free((char *)p - TEXT_HEADER);
}

INLINE void drop_array(void *p) { // but not its items
  if (p && COUNT(p) > 0 && count_down(p) == 0) mem_free((char *)p - ARR_HEADER);
}

static void destroy_object(void *Obj);
void xr_unset_exception(void);

void xr_incref_str(void *p)  { keep(p); }
void xr_incref_ustr(void *p) { keep(p); }
void xr_incref_arr(void *p)  { keep(p); }
void xr_incref_obj(void *p)  { if (p) count_up(p); }

void xr_decref_str(void **v)  { void *p = *v; if (p) { *v = NULL; drop(p); } }
void xr_decref_ustr(void **v) { void *p = *v; if (p) { *v = NULL; drop(p); } }
void xr_decref_arr(void **v)  { void *p = *v; if (p) { *v = NULL; drop_array(p); } }
void xr_decref_obj(void **v) {
  void *p = *v;
  if (p && count_down(p) <= 0) {
    *v = NULL;
    destroy_object(p);
  }
}

/* ---- text -------------------------------------------------------------- */

INLINE i64 str_len(const void *s) { return s ? LEN(s) : 0; }

// Of Length chars, that are not set. Not for a Length of 0
static char *str_new(i64 Length) {
  i64 *p = mem_get(TEXT_HEADER + Length + 1);
  p[0] = ANSI_TEXT;
  p[1] = 1;
  p[2] = Length;
  char *s = (char *)(p + 3);
  s[Length] = 0;
  return s;
}

static char *str_make(const char *Text, i64 Length) {
  if (Length <= 0) return NULL;
  char *s = str_new(Length);
  memcpy(s, Text, Length);
  return s;
}

INLINE void str_give(void *Var, char *s) { // s has a reference for it
  char *Old = *(char **)Var;
  *(char **)Var = s;
  drop(Old);
}

static void str_text(void *Var, const char *Text) { str_give(Var, str_make(Text, strlen(Text))); }

void xr_str_set(char **Var, char *s) {
  char *Old = *Var;
  keep(s);
  *Var = s;
  drop(Old);
}

void xr_str_char(char **Var, char c) { str_give(Var, str_make(&c, 1)); }

void xr_str_cat(char **Var, char *a, char *b) {
  i64 na = str_len(a), nb = str_len(b);
  if (na == 0 || nb == 0) {
    char *s = na ? a : b;
    if (na + nb == 0) s = NULL;
    if (s == *Var) return;
    keep(s);
    str_give(Var, s);
    return;
  }
  if (a == *Var && COUNT(a) == 1) { // a := a + b, and nobody else has it
    i64 *p = (i64 *)a - 3;
    int Same = a == b;
    if (room(TEXT_HEADER + na + nb + 1) != room(TEXT_HEADER + na + 1)) p = mem_resize(p, TEXT_HEADER + na + nb + 1);
    a = (char *)(p + 3);
    memcpy(a + na, Same ? a : b, nb);
    a[na + nb] = 0;
    p[2] = na + nb;
    *Var = a;
    return;
  }
  char *s = str_new(na + nb);
  memcpy(s, a, na);
  memcpy(s + na, b, nb);
  str_give(Var, s);
}

void xr_str_unique(char **Var) {
  char *s = *Var;
  if (s && COUNT(s) < 0) *Var = str_make(s, LEN(s));
}

static void str_resize(char **Var, i64 Length) {
  char *s = *Var;
  i64 Old = str_len(s);
  if (Length <= 0) { str_give(Var, NULL); return; }
  if (s && COUNT(s) == 1) {
    i64 *p = (i64 *)s - 3;
    if (room(TEXT_HEADER + Length + 1) != room(TEXT_HEADER + Old + 1)) p = mem_resize(p, TEXT_HEADER + Length + 1);
    s = (char *)(p + 3);
    p[2] = Length;
    s[Length] = 0;
    *Var = s;
    return;
  }
  char *New = str_new(Length);
  memcpy(New, s, Old < Length ? Old : Length);
  str_give(Var, New);
}

// UTF-16, with the length in chars

static uint16_t *ustr_new(i64 Length) {
  i64 *p = mem_get(TEXT_HEADER + 2 * Length + 2);
  p[0] = WIDE_TEXT;
  p[1] = 1;
  p[2] = Length;
  uint16_t *s = (uint16_t *)(p + 3);
  s[Length] = 0;
  return s;
}

// How many UTF-16 chars the text is, and them if Out is given
static i64 utf16(const char *Text, i64 Length, uint16_t *Out) {
  const u8 *s = (const u8 *)Text, *End = s + Length;
  i64 n = 0;
  while (s < End) {
    uint32_t c = *s++;
    int More = c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : c >= 0xC0 ? 1 : 0;
    if (More) {
      c &= 0x3F >> More;
      while (More-- > 0 && s < End && (*s & 0xC0) == 0x80) c = c << 6 | (*s++ & 0x3F);
    }
    if (c > 0xFFFF) {
      if (Out) { Out[n] = 0xD800 + ((c - 0x10000) >> 10); Out[n + 1] = 0xDC00 + ((c - 0x10000) & 0x3FF); }
      n += 2;
    } else {
      if (Out) Out[n] = c;
      n++;
    }
  }
  return n;
}

void xr_ustr_set(uint16_t **Var, char *Utf8) {
  uint16_t *s = NULL;
  i64 n = utf16(Utf8, str_len(Utf8), NULL);
  if (n) { s = ustr_new(n); utf16(Utf8, LEN(Utf8), s); }
  str_give(Var, (char *)s);
}

// One char of up to 16 bits, as UTF-8
void xr_str_uchar(char **Var, uint16_t c) {
  char Text[3];
  if (c < 0x80) { xr_str_char(Var, (char)c); return; }
  int n = c < 0x800 ? 2 : 3;
  if (n == 3) Text[0] = (char)(0xE0 | c >> 12);
  Text[n - 2] = (char)(n == 2 ? 0xC0 | c >> 6 : 0x80 | (c >> 6 & 0x3F));
  Text[n - 1] = (char)(0x80 | (c & 0x3F));
  str_give(Var, str_make(Text, n));
}

void xr_ustr_char(uint16_t **Var, uint16_t c) {
  uint16_t *s = ustr_new(1);
  s[0] = c;
  str_give(Var, (char *)s);
}

void xr_ustr_cat(uint16_t **Var, uint16_t *a, uint16_t *b) {
  i64 na = str_len(a), nb = str_len(b);
  uint16_t *s = NULL;
  if (na + nb) {
    s = ustr_new(na + nb);
    memcpy(s, a, 2 * na);
    memcpy(s + na, b, 2 * nb);
  }
  str_give(Var, (char *)s);
}

// As Windows takes a path. To be freed
static uint16_t *wide(const char *s) {
  i64 n = utf16(s, str_len(s), NULL);
  uint16_t *w = mem_get(2 * n + 2);
  utf16(s, str_len(s), w);
  w[n] = 0;
  return w;
}

/* ---- output ------------------------------------------------------------ */

static char             OutBuffer[1 << 16];
static uint32_t         OutCount;
static HANDLE           OutFile;
static int              OutDirect; // a console: each line at once
static CRITICAL_SECTION OutLock;

// What a host takes over, of a program that it has compiled to memory. Data is
// given back to each. Error: 0 when the report is to be printed after all. See
// TNativeProgram in xpr.machine.pas
typedef struct {
  void *Data;
  int  (*Call)(void *Data, void *Func, void **Params, void *Result); // a routine of the host's. 1: it raised, and has called xr_host_raise
  void (*Output)(void *Data, const char *Text, i64 Length, int NewLine);
  int  (*Error)(void *Data, const char *Class, const char *Message, i64 Length, const char *File, i64 Line, i64 Column, const char *Trace);
} Host;
Host xr_host;

static void out_flush(void) {
  uint32_t Done = 0, n;
  while (Done < OutCount && WriteFile(OutFile, OutBuffer + Done, OutCount - Done, &n, NULL) && n) Done += n;
  OutCount = 0;
}

static void out_add(const char *Text, i64 Length) {
  while (Length > 0) {
    if (OutCount == sizeof(OutBuffer)) out_flush();
    i64 n = sizeof(OutBuffer) - OutCount;
    if (n > Length) n = Length;
    memcpy(OutBuffer + OutCount, Text, n);
    OutCount += n;
    Text     += n;
    Length   -= n;
  }
}

static void out(const char *Text, i64 Length, int NewLine) {
  stack_check();
  if (UNLIKELY(xr_host.Output != NULL)) { xr_host.Output(xr_host.Data, Text ? Text : "", Length, NewLine); return; }
  EnterCriticalSection(&OutLock);
  out_add(Text, Length);
  if (NewLine) out_add("\r\n", 2);
  if (OutDirect) out_flush();
  LeaveCriticalSection(&OutLock);
}

static void out_text(const char *Text) { out(Text, strlen(Text), 0); }

void xr_print(char *s) { out(s, str_len(s), 1); }

/* ---- errors ------------------------------------------------------------ */

static void add_trace(Thread *t, Location Loc) {
  if (t->TraceCount < TRACE_MAX) t->Trace[t->TraceCount] = Loc;
  t->TraceCount++;
}

// Its reference. Message, the first field, goes with it
static void release_exception(void *Obj) {
  if (Obj) xr_decref_obj(&Obj);
}

COLD static void raise_text(int Kind, char *Message, Location Loc) {
  Thread *t = self();
  char *Template = Templates[Kind] ? Templates[Kind] : Templates[E_GENERIC];
  t->TraceCount = 0;
  if (Loc) add_trace(t, Loc);
  if (!Template && xr_host.Data) { // a host calls the program without having run it
    drop(t->Plain);
    t->Plain = Message ? Message : str_make("error", 5);
    if (t->Current) xr_unset_exception();
    return;
  }
  if (!Template) { // the exception classes themselves are not there yet
    out_text("Fatal: ");
    out(Message, str_len(Message), 1);
    out_flush();
    ExitProcess(1);
  }
  i64  *p   = mem_zero_now(((i64 *)Template)[-1]);
  void *Obj = p + 3;
  p[0] = CLASS(Template);
  p[1] = 1;
  p[2] = ((i64 *)Template)[-1];
  *(char **)Obj = Message;
  void *Old = t->Current;
  t->Current = Obj;
  release_exception(Old);
}

COLD static void raise(int Kind, const char *Message, Location Loc) {
  i64   n = strlen(Message);
  char *p = (char *)mem_get_now(TEXT_HEADER + n + 1) + TEXT_HEADER;
  ((i64 *)p)[-3] = ANSI_TEXT;
  COUNT(p) = 1;
  LEN(p)   = n;
  memcpy(p, Message, n + 1);
  raise_text(Kind, p, Loc);
}

COLD void xr_raise_div(Location Loc) { raise(E_DIV, "Division by zero", Loc); }

/* ---- faults ------------------------------------------------------------- */

// The program tests no pointer: the processor finds a bad one, and Windows looks for
// who handles that, up the stack. Those are the functions of the program that have a
// handler (compiler/xpr.llvm.pas), and call_script.

#define ACCESS_VIOLATION 0xC0000005
#define STACK_OVERFLOW   0xC00000FD
#define OWN_FAULT        0xE0587072 // from fault()

typedef struct { uint32_t Code, Flags; void *Next, *Address; uint32_t Count; u64 Info[15]; } Record;
Record **__current_exception(void); // ucrtbase, in a handler

// As if the processor had found it
COLD __attribute__((noreturn)) static void fault(int Kind) {
  u64 Info = Kind;
  RaiseException(OWN_FAULT, 1, 1, &Info);
  __builtin_unreachable();
}

void xr_abstract(void) { fault(E_ABSTRACT); }

COLD static void stack_is_low(void) {
  Thread *t = self();
  if (t->Deep && stack_here() > stack_end() + STACK_KEPT / 3) return;
  t->Deep = 1;
  fault(E_STACK);
}

// Windows tells once that the stack is full: the page that it watches is used then.
// Another is set, as soon as the handlers are back where there is room.
COLD static void stack_guard(Thread *t) {
  char *Here = stack_here(), *End = stack_end(), *At = End + STACK_KEPT;
  uint32_t Old;
  if (Here < At + STACK_ROOM + 8192) At = Here - STACK_KEPT / 3; else t->Deep = 0;
  if (At < End + 16384) return;
  VirtualProtect((void *)((u64)At & ~(u64)4095), 16384, 0x104 /* to read and write, and a guard */, &Old);
}

COLD static int take_fault(const Record *r) {
  Thread *t = self();
  switch (r->Code) {
    case ACCESS_VIOLATION: t->Fault = E_ACCESS; break;
    case STACK_OVERFLOW:   t->Fault = E_STACK; t->Deep = 1; break;
    case OWN_FAULT:        t->Fault = r->Info[0]; break;
    default:               t->Fault = E_GENERIC; t->FaultCode = r->Code; return 0;
  }
  // it went to nil, or took the class of nil for a method
  t->OfRoutine = r->Code == ACCESS_VIOLATION && (r->Info[0] == 8 || r->Info[1] == (u64)-24);
  return 1;
}

// The program's handlers, before the stack is unwound to them. They take all
COLD void xr_caught(void) { take_fault(*__current_exception()); }

// Of the handlers here: is it for them?
COLD static int32_t is_fault(void *Info) { return take_fault(*(Record **)Info); }

COLD static void let_go(CRITICAL_SECTION *c) {
  while (c->a[2] == (void *)(u64)GetCurrentThreadId()) LeaveCriticalSection(c);
}

// The handler starts: makes an exception of it
COLD void xr_fault(Location Loc) {
  Thread *t = self();
  let_go(&Lock); // a bad pointer that it gave to the runtime
  let_go(&OutLock);
  if (t->Deep) stack_guard(t);
  char Text[64] = "External exception ";
  if (t->Fault == E_GENERIC) {
    char *p = Text + strlen(Text);
    for (int i = 28; i >= 0; i -= 4) *p++ = "0123456789ABCDEF"[t->FaultCode >> i & 15];
    *p = 0;
  }
  raise(t->Fault, t->Fault == E_GENERIC   ? Text :
                  t->Fault == E_STACK    ? "Stack overflow" :
                  t->Fault == E_ABSTRACT ? "Abstract method called or invalid VMT" :
                  t->OfRoutine           ? "Access violation: call of a nil routine" : "Access violation", Loc);
}

static const Entry *entry_of(Routine Func) {
  for (i64 i = 0; i < xm_entry_count; i++)
    if (xm_entries[i].Func == Func) return &xm_entries[i];
  return NULL;
}

static Thunk thunk_of(Routine Func) {
  const Entry *e = entry_of(Func);
  return e ? e->Call : NULL;
}

// All that the runtime runs of the program goes by here
__attribute__((noinline)) static int call_script(Thunk Func, void **Args, i64 Count, void **Refs) {
  __try {
    return Func(Args, Count, Refs);
  } __except (is_fault(__exception_info())) {
    xr_fault(0);
    return 1;
  }
}

__attribute__((noinline)) static int call_main(void) {
  __try {
    return xm_main();
  } __except (is_fault(__exception_info())) {
    xr_fault(0);
    return 1;
  }
}

/* ---- errors, more ------------------------------------------------------- */

COLD void xr_raise_range(void *Array, i64 Index, int IsText, void *Template, Location Loc) {
  char Text[128];
  if (!Array) print(Text, sizeof(Text), "Out of range, array is empty!");
  else        print(Text, sizeof(Text), "Out of range: Index=%lld for Array[0..%lld]", Index, LEN(Array) - IsText);
  void *Kept = Templates[E_RANGE];
  Templates[E_RANGE] = Template;
  raise(E_RANGE, Text, Loc);
  Templates[E_RANGE] = Kept;
}

// By the script, which gives its reference away
COLD void xr_raise(void *Obj, Location Loc) {
  Thread *t = self();
  if (t->Halting) return;
  if (Obj == t->Current && Obj) return; // the one it handles, once more
  if (!Obj) { raise(E_ACCESS, "Access violation", Loc); return; }
  t->TraceCount = 0;
  add_trace(t, Loc);
  void *Old = t->Current;
  t->Current = Obj;
  release_exception(Old);
}

COLD void xr_at(Location Loc) { add_trace(self(), Loc); }

COLD int xr_is_halting(void) { return self()->Halting; }
COLD int xr_is_stopped(void) { return self()->Halting == 2; }

void xr_get_exception(void **Var) {
  Thread *t = self();
  void *Old = *Var;
  if (UNLIKELY(t->Deep)) stack_guard(t);
  if (Old == t->Current) return;
  xr_incref_obj(t->Current);
  *Var = t->Current;
  release_exception(Old);
}

void xr_unset_exception(void) {
  Thread *t = self();
  void *Old = t->Current;
  t->Current = NULL;
  release_exception(Old);
}

void xr_set_template(int Kind, void *Obj) {
  if (Kind < 0 || Kind >= E_COUNT) return;
  if (KeepTemplates && Obj) count_up(Obj); // a host may call the program when it has ended
  Templates[Kind] = Obj;
}

// The same as xr_unhandled prints, for the host's own report
COLD static int tell_host(Thread *t, char *Message) {
  Location At = t->TraceCount ? t->Trace[0] : 0;
  char *Trace = mem_get_now(1024 * (TRACE_MAX + 1)), *o = Trace;
  *o = 0;
  for (int i = 0; i < t->TraceCount && i < TRACE_MAX; i++) {
    const char *Name = xm_functions[t->Trace[i] >> 32 & 0x3FFFF];
    int n = print(o, 1000, "%s%s%s(%s:%d:%d)\r\n", i ? "  at " : "from ", Name ? Name : "", Name ? " " : "",
                  xm_files[t->Trace[i] >> 50], (int)(t->Trace[i] >> 12 & 0xFFFFF) - 1, (int)(t->Trace[i] & 0xFFF));
    if (n > 0) o += n;
  }
  if (t->TraceCount > TRACE_MAX) print(o, 100, "  ... and %d more calls\r\n", t->TraceCount - TRACE_MAX);
  int Told = xr_host.Error(xr_host.Data, t->Current ? xm_classes[CLASS(t->Current)].Name : "", Message ? Message : "", str_len(Message),
                At ? xm_files[At >> 50] : "", (i64)(At >> 12 & 0xFFFFF) - 1, (i64)(At & 0xFFF), Trace);
  mem_free(Trace);
  return Told;
}

// Nobody handled the current exception
COLD void xr_unhandled(void) {
  Thread *t = self();
  char Text[256];
  if (t->Halting || (!t->Current && !t->Plain)) return;
  char *Message = t->Current ? *(char **)t->Current : t->Plain;
  if (!ExitCode) ExitCode = 1;
  if (xr_host.Error && tell_host(t, Message)) {
    xr_unset_exception();
    drop(t->Plain);
    t->Plain = NULL;
    return;
  }
  EnterCriticalSection(&OutLock);
  out_text("=== Fatal RuntimeError ====================\r\n");
  out(Message, str_len(Message), 1);
  for (int i = 0; i < t->TraceCount && i < TRACE_MAX; i++) {
    Location Loc = t->Trace[i];
    const char *Name = xm_functions[Loc >> 32 & 0x3FFFF];
    out_text(i ? "  at " : "from ");
    if (Name) { out_text(Name); out_text(" "); }
    out_text("(");
    out_text(xm_files[Loc >> 50]);
    print(Text, sizeof(Text), ":%d:%d)\r\n", (int)(Loc >> 12 & 0xFFFFF) - 1, (int)(Loc & 0xFFF));
    out_text(Text);
  }
  if (t->TraceCount > TRACE_MAX) {
    print(Text, sizeof(Text), "  ... and %d more calls\r\n", t->TraceCount - TRACE_MAX);
    out_text(Text);
  }
  out_flush();
  LeaveCriticalSection(&OutLock);
  xr_unset_exception();
  drop(t->Plain);
  t->Plain = NULL;
}

/* ---- objects ----------------------------------------------------------- */

static void cycle_add(void *Obj);
static void cycle_remove(void *Obj);

void *xr_new(i64 ClassID, i64 Size) {
  i64 *p = mem_zero(Size);
  p[0] = ClassID;
  p[1] = 1;
  p[2] = Size;
  if (UNLIKELY(xm_classes[ClassID].HasCycles)) cycle_add(p + 3);
  return p + 3;
}

void xr_release(void **Var) {
  void *p = *Var;
  *Var = NULL;
  if (p) mem_free((char *)p - HEADER);
}

static int is_a(i64 ID, i64 Wanted) {
  for (; ID >= 0; ID = xm_classes[ID].ParentID)
    if (ID == Wanted) return 1;
  return 0;
}

u8 xr_is(void *Obj, int ClassID) { return Obj && is_a(CLASS(Obj), ClassID); }

int xr_cast(void **Var, void *Obj, int ClassID, Location Loc) {
  if (!Obj) { *Var = NULL; return 0; }
  if (UNLIKELY(!is_a(CLASS(Obj), ClassID))) {
    char Text[512];
    print(Text, sizeof(Text), "Invalid class cast: cannot cast an object of class %s to %s",
          xm_classes[CLASS(Obj)].Name, xm_classes[ClassID].Name);
    raise(E_CAST, Text, Loc);
    return 1;
  }
  count_up(Obj);
  *Var = Obj;
  return 0;
}

static void release_fields(char *Base, const Field *Fields, int First, int Last) {
  for (int k = First; k <= Last; k++) {
    const Field *f = &Fields[k];
    if (f->Kind == 0) { // a static array
      for (i64 n = 0; n < f->Count; n++)
        release_fields(Base + f->Offset + n * f->ItemSize, Fields, f->ItemFirst, f->ItemLast);
      continue;
    }
    void **Slot = (void **)(Base + f->Offset);
    char *p = *Slot;
    if (!p) continue;
    *Slot = NULL;
    switch (f->Kind) {
      case KIND_CLASS:
        if (count_down(p) <= 0) destroy_object(p);
        break;
      case KIND_ARRAY:
        if (COUNT(p) > 0 && count_down(p) == 0) {
          if (f->ItemLast >= f->ItemFirst)
            for (i64 n = 0; n <= LEN(p); n++)
              release_fields(p + n * f->ItemSize, Fields, f->ItemFirst, f->ItemLast);
          mem_free(p - ARR_HEADER);
        }
        break;
      default:
        drop(p);
    }
  }
}

static void finalize_object(void *Obj) {
  const Class *c = &xm_classes[CLASS(Obj)];
  if (c->HasCycles) cycle_remove(Obj);
  release_fields(Obj, c->Fields, 0, c->FieldCount - 1);
}

// The + 1 keeps its count from being 0, which a cycle collection would take for garbage
static void queue_dying(Thread *t, void *Obj) {
  COUNT(Obj) = (i64)t->Dying + 1;
  t->Dying = Obj;
}

static void *next_dying(Thread *t) {
  void *Obj = t->Dying;
  t->Dying = (void *)(COUNT(Obj) - 1);
  return Obj;
}

// Frees an object whose last reference is gone, then those it alone kept. One after
// the other: a long list would overflow the stack if nested. Its Free is not called.
static void destroy_object(void *Obj) {
  Thread *t = self();
  void *Last = t->Dying; // a release further out handles these
  queue_dying(t, Obj);
  if (t->Releasing) return;
  t->Releasing = 1;
  while (t->Dying != Last) {
    Obj = next_dying(t);
    finalize_object(Obj);
    mem_free((char *)Obj - HEADER);
  }
  t->Releasing = 0;
}

// The same for __object_free (system/internals.xpr): stops at an object whose class
// has a Free, and gives it with a count of 1. That is called, then this with Done set.
int xn_ObjectRelease(void **Params, void *Result) {
  void   *Obj  = *(void **)Params[0];
  int     Done = *(u8 *)Params[1];
  void   *Next = NULL;
  Thread *t;
  if (Done) {
    if (count_down(Obj) > 0) Obj = NULL; // its Free stored it somewhere: it lives on
  } else if (xm_classes[CLASS(Obj)].Free) {
    *(void **)Result = Obj;
    return 0;
  }
  t = self();
  t->Releasing = 1;
  if (Obj) {
    finalize_object(Obj);
    mem_free((char *)Obj - HEADER);
  }
  while (t->Dying && !Next) {
    Obj = next_dying(t);
    if (xm_classes[CLASS(Obj)].Free) {
      COUNT(Obj) = 1;
      Next = Obj;
    } else {
      finalize_object(Obj);
      mem_free((char *)Obj - HEADER);
    }
  }
  t->Releasing = 0;
  *(void **)Result = Next;
  return 0;
}

int xn_ObjectFreeBody(void **Params, void *Result) {
  *(Routine *)Result = xm_classes[CLASS(*(void **)Params[0])].Free;
  return 0;
}

/* ---- objects that keep only each other alive --------------------------- */

/* Only objects of a class that can form a cycle are listed. A collection counts, for
   each, the references that come from other listed objects. One with more references
   than that is held from outside: it stays, with all it reaches. The rest is freed.
   Nothing is collected while another thread is inside the program. */

#define MIN_LIMIT 4096
#define SLOT(p)   (((i64 *)(p))[-1])

static void **Listed;
static i64    ListedCount, ListedSize, ListedLimit = MIN_LIMIT;

static i64 cycle_collect(void);

static void cycle_add(void *Obj) {
  EnterCriticalSection(&Lock);
  if (ListedCount >= ListedLimit) cycle_collect();
  if (ListedCount == ListedSize) {
    ListedSize = 2 * ListedSize + 64;
    Listed = mem_resize_now(Listed, ListedSize * sizeof(void *));
  }
  Listed[ListedCount] = Obj;
  SLOT(Obj) = ListedCount++;
  LeaveCriticalSection(&Lock);
}

static void cycle_remove(void *Obj) {
  EnterCriticalSection(&Lock);
  i64 n = SLOT(Obj);
  Listed[n] = Listed[--ListedCount];
  SLOT(Listed[n]) = n;
  if (ListedLimit > MIN_LIMIT && ListedCount < ListedLimit / 4) ListedLimit /= 2;
  LeaveCriticalSection(&Lock);
}

enum { VISIT_COUNT, VISIT_RESTORE, VISIT_KEEP };

typedef struct { i64 *Outside; void **Work; i64 Top; } Walk;

// An array may have several owners: VISIT_COUNT counts its references down too, and
// looks at the items when none are left, so all came from here
static void cycle_visit(Walk *w, char *Base, const Field *Fields, int First, int Last, int What) {
  for (int k = First; k <= Last; k++) {
    const Field *f = &Fields[k];
    if (f->Kind == 0) {
      for (i64 n = 0; n < f->Count; n++)
        cycle_visit(w, Base + f->Offset + n * f->ItemSize, Fields, f->ItemFirst, f->ItemLast, What);
      continue;
    }
    char *p = *(char **)(Base + f->Offset);
    if (!p) continue;
    if (f->Kind == KIND_ARRAY) {
      if (f->ItemLast < f->ItemFirst || COUNT(p) < 0) continue;
      int Inside = What == VISIT_KEEP || COUNT(p) == (What == VISIT_COUNT);
      if (What == VISIT_COUNT)   COUNT(p)--;
      if (What == VISIT_RESTORE) COUNT(p)++;
      if (Inside)
        for (i64 n = 0; n <= LEN(p); n++)
          cycle_visit(w, p + n * f->ItemSize, Fields, f->ItemFirst, f->ItemLast, What);
    } else if (f->Kind == KIND_CLASS && What != VISIT_RESTORE) {
      i64 n = SLOT(p); // or a size, for an object that is not listed
      if (n < 0 || n >= ListedCount || Listed[n] != p) continue;
      if (What == VISIT_COUNT) w->Outside[n]--;
      else if (w->Outside[n] == 0) {
        w->Outside[n] = 1;
        w->Work[w->Top++] = p;
      }
    }
  }
}

static void cycle_visit_object(Walk *w, void *Obj, int What) {
  const Class *c = &xm_classes[CLASS(Obj)];
  cycle_visit(w, Obj, c->Fields, 0, c->FieldCount - 1, What);
}

static i64 cycle_collect(void) {
  Walk w;
  i64 i, Found = 0;
  EnterCriticalSection(&Lock);
  if (ListedCount == 0 || ThreadsInside > (self()->Depth > 0)) {
    LeaveCriticalSection(&Lock);
    return 0;
  }
  w.Outside = mem_get_now(ListedCount * sizeof(i64));
  w.Work    = mem_get_now(ListedCount * sizeof(void *));
  w.Top     = 0;
  for (i = 0; i < ListedCount; i++) w.Outside[i] = COUNT(Listed[i]);
  for (i = 0; i < ListedCount; i++) cycle_visit_object(&w, Listed[i], VISIT_COUNT);
  for (i = 0; i < ListedCount; i++) cycle_visit_object(&w, Listed[i], VISIT_RESTORE);
  for (i = 0; i < ListedCount; i++)
    if (w.Outside[i]) w.Work[w.Top++] = Listed[i];
  while (w.Top > 0) cycle_visit_object(&w, w.Work[--w.Top], VISIT_KEEP);

  // a reference more on each keeps them all in place while their fields go
  for (i = 0; i < ListedCount; i++)
    if (!w.Outside[i]) {
      COUNT(Listed[i])++;
      w.Work[Found++] = Listed[i];
    }
  for (i = 0; i < Found; i++) finalize_object(w.Work[i]);
  for (i = 0; i < Found; i++) mem_free((char *)w.Work[i] - HEADER);
  mem_free(w.Outside);
  mem_free(w.Work);
  ListedLimit = 2 * ListedCount;
  if (ListedLimit < MIN_LIMIT) ListedLimit = MIN_LIMIT;
  LeaveCriticalSection(&Lock);
  return Found;
}

/* ---- threads ----------------------------------------------------------- */

static void thread_enter(Thread *t) {
  if (t->Depth++ == 0) {
    EnterCriticalSection(&Lock); // a collection is not to be going on
    ThreadsInside++;
    LeaveCriticalSection(&Lock);
  }
}

static void thread_leave(Thread *t) {
  if (--t->Depth == 0) __atomic_sub_fetch(&ThreadsInside, 1, __ATOMIC_SEQ_CST);
}

typedef struct {
  const Entry *Info; // NULL when it was started with nil
  i64   Count, RefCount;
  void **Args, **Refs;
  char *Values;
} Start;

static uint32_t thread_run(void *Data) {
  Start  *s = Data;
  Thread *t = self();
  t->Depth = 1; // counted by who started it
  if (call_script(s->Info ? s->Info->Call : NULL, s->Args, s->Count, s->Refs)) xr_unhandled();
  if (t->Current) xr_unset_exception();
  for (i64 i = 0; s->Info && i < s->Count + s->RefCount && i < s->Info->Count; i++) {
    void **v = i < s->Count ? s->Args[i] : s->Refs[i - s->Count];
    switch (s->Info->Params[i].Size < 0 ? 0 : s->Info->Params[i].Kind) {
      case KIND_STRING: case KIND_USTRING: xr_decref_str(v); break;
      case KIND_ARRAY: xr_decref_arr(v); break;
      case KIND_CLASS: xr_decref_obj(v); break;
    }
  }
  mem_free(s->Values);
  mem_free(s->Args);
  mem_free(s);
  TlsSetValue(TlsSlot, NULL);
  thread_leave(t);
  free(t);
  return 0;
}

// The values are copied, with a reference of their own: who starts it may go on
i64 xr_spawn(Routine Func, i64 Count, void **Args, i64 RefCount, void **Refs) {
  Start *s = mem_zero(sizeof(Start));
  i64 i, Size = 0;
  s->Info     = entry_of(Func);
  s->Count    = Count;
  s->RefCount = RefCount;
  s->Args     = mem_zero((Count + RefCount + 1) * sizeof(void *));
  s->Refs     = s->Args + Count;
  for (i = 0; i < Count + RefCount; i++) {
    i64 n = s->Info && i < s->Info->Count ? s->Info->Params[i].Size : -1;
    if (n > 0) Size += (n + 15) & ~15;
  }
  s->Values = mem_zero(Size + 16);
  Size = 0;
  Multi = 1;
  for (i = 0; i < Count + RefCount; i++) {
    void *From = i < Count ? Args[i] : Refs[i - Count];
    i64 n = s->Info && i < s->Info->Count ? s->Info->Params[i].Size : -1;
    if (n < 0) { s->Args[i] = From; continue; } // the variable itself
    s->Args[i] = s->Values + Size;
    memcpy(s->Args[i], From, n);
    Size += (n + 15) & ~15;
    if (s->Info->Params[i].Kind == KIND_CLASS) xr_incref_obj(*(void **)s->Args[i]);
    else if (s->Info->Params[i].Kind)          keep(*(void **)s->Args[i]);
  }
  EnterCriticalSection(&Lock);
  ThreadsInside++;
  LeaveCriticalSection(&Lock);
  return (i64)CreateThread(NULL, 16 << 20, thread_run, s, 0x10000 /* the size is of the reserve */, NULL);
}

/* ---- C calls the program ------------------------------------------------ */

typedef struct Callback {
  Routine Func;
  Thunk   Call;            // of that
  i64   Count;
  void **Refs;
  u8    Code[32];          // the pointer that C has
  struct Callback *Next;   // of those that are shared, or not used
  int   State;             // CB_
} Callback;

enum { CB_UNUSED, CB_OWNED, CB_SHARED };

static Callback *Shared, *Unused;

static void *callback_make(void *Stub, Routine Func, i64 Count, void **Refs, int IsShared) {
  Callback *c;
  EnterCriticalSection(&Lock);
  if (IsShared)
    for (c = Shared; c; c = c->Next)
      if (c->Func == Func) { // the same pointer each time
        LeaveCriticalSection(&Lock);
        return c->Code;
      }
  if (!Unused) {
    c = VirtualAlloc(NULL, 65536, 0x3000, 0x40);
    if (!c) no_memory();
    for (int i = 0; i < 65536 / (int)sizeof(Callback); i++) { c[i].Next = Unused; Unused = &c[i]; }
  }
  c = Unused;
  Unused = c->Next;
  c->Func  = Func;
  c->Call  = thunk_of(Func);
  c->Count = Count;
  c->Refs  = NULL;
  c->State = IsShared ? CB_SHARED : CB_OWNED;
  c->Next  = NULL;
  if (Count > 0) {
    c->Refs = mem_get_now(Count * sizeof(void *));
    memcpy(c->Refs, Refs, Count * sizeof(void *));
  }
  // mov r10, c; mov r11, Stub; jmp r11 (LLVM takes a `nest` argument in r10)
  u8 *p = c->Code;
  p[0] = 0x49; p[1] = 0xBA; memcpy(p + 2, &c, 8);
  p[10] = 0x49; p[11] = 0xBB; memcpy(p + 12, &Stub, 8);
  p[20] = 0x41; p[21] = 0xFF; p[22] = 0xE3;
  if (IsShared) { c->Next = Shared; Shared = c; }
  LeaveCriticalSection(&Lock);
  return c->Code;
}

void *xr_callback(void *Stub, Routine Func, i64 Count, void **Refs) { return Func ? callback_make(Stub, Func, Count, Refs, 0) : NULL; }
void *xr_shared_callback(void *Stub, Routine Func)                { return Func ? callback_make(Stub, Func, 0, NULL, 1) : NULL; }

int xn_FreeCallback(void **Params, void *Result) {
  u8 *p = *(u8 **)Params[0];
  if (!p) return 0;
  Callback *c = (Callback *)(p - offsetof(Callback, Code));
  EnterCriticalSection(&Lock);
  if (c->State == CB_OWNED) { // a shared one stays
    mem_free(c->Refs);
    c->Refs  = NULL;
    c->State = CB_UNUSED;
    c->Next  = Unused;
    Unused   = c;
  }
  LeaveCriticalSection(&Lock);
  return 0;
}

// The exception that the program handles now, if any, is not the callback's
static void enter_callback(void **Save) {
  Thread *t = TlsGetValue(TlsSlot);
  if (!t) t = new_thread_state(); // a thread of the C code's own
  thread_enter(t);
  Save[0] = t->Current;
  Save[1] = (void *)(i64)t->Halting;
  t->Current = NULL;
}

static void leave_callback(void **Save) {
  Thread *t = self();
  if (t->Current) xr_unset_exception();
  t->Current = Save[0];
  t->Halting = (int)(i64)Save[1];
  thread_leave(t);
}

static void callback_failed(void) {
  Thread *t = self();
  if (t->Halting || !t->Current) return;
  if (t->Depth < 2) { xr_unhandled(); return; } // there is no caller to raise it in
  if (t->CallbackError) return;                 // the first one is kept
  t->CallbackError = t->Current;
  t->Current = NULL;
  __atomic_add_fetch(&xr_callback_error, 1, __ATOMIC_SEQ_CST);
}

// From the code that C has the address of, with where it put the arguments
void xr_run_callback(Callback *c, void **Args, i64 Count) {
  void *Save[2];
  enter_callback(Save);
  if (call_script(c->Call, Args, Count, c->Refs)) callback_failed();
  leave_callback(Save);
}

// A C function has returned, and some thread has such an error
int xr_after_native(Location Loc) {
  Thread *t = self();
  if (!t->CallbackError) return 0;
  void *Old = t->Current;
  t->Current = t->CallbackError;
  t->CallbackError = NULL;
  __atomic_sub_fetch(&xr_callback_error, 1, __ATOMIC_SEQ_CST);
  release_exception(Old);
  if (Loc) add_trace(t, Loc);
  return 1;
}

static HANDLE load_library(const char *Name) { // text as Express has it
  uint16_t *w = wide(Name);
  HANDLE h = LoadLibraryW(w);
  mem_free(w);
  return h;
}

// Finds a C function, the first time that the program calls it
int xr_import(void **Slot, const char *Lib, const char *Sym, Location Loc) {
  char Text[512];
  char *Name = str_make(Lib, strlen(Lib));
  HANDLE h = Lib[0] ? load_library(Name) : NULL;
  drop(Name);
  if (h) *Slot = GetProcAddress(h, Sym);
  if (*Slot) return 0;
  if (h) print(Text, sizeof(Text), "Cannot find `%s` in the library `%s`", Sym, Lib);
  else   print(Text, sizeof(Text), "Cannot load the library `%s`, for `%s`", Lib, Sym);
  raise(E_GENERIC, Text, Loc);
  return 1;
}

/* ---- arithmetic --------------------------------------------------------- */

i64 xr_ipow(i64 Base, i64 Exp) {
  u64 b = Base, r = 1;
  if (Exp < 0) return 0;
  for (; Exp; Exp >>= 1, b *= b)
    if (Exp & 1) r *= b;
  return r;
}

double xr_pow(double a, double b)  { return pow(a, b); }
double xr_fmod(double a, double b) { return fmod(a, b); }

/* ---- natives ------------------------------------------------------------ */

#define NATIVE(Name) int xn_##Name(void **P, void *R)
#define INT(n)       (*(i64 *)P[n])
#define DBL(n)       (*(double *)P[n])
#define PTR(n)       (*(void **)P[n])
#define STR(n)       (*(char **)P[n])
#define RET_INT(v)   { *(i64 *)R = (v); return 0; }
#define RET_DBL(v)   { *(double *)R = (v); return 0; }
#define RET_BOOL(v)  { *(u8 *)R = (v); return 0; }
#define RET_U32(v)   { *(uint32_t *)R = (v); return 0; }

NATIVE(AtomicIncRef) { keep(PTR(0)); return 0; }
NATIVE(AtomicDecRef) { void *p = PTR(0); if (COUNT(p) > 0) count_down(p); return 0; }

NATIVE(OutOfMemory) { raise(E_MEMORY, "Out of memory", 0); return 1; }

// The length of an array whose items are plain values. See __array_setlength.
NATIVE(ArraySetLengthRaw) {
  char *p = PTR(0);
  i64 New = INT(1), Size = INT(2);
  if (New < 0) New = 0;
  i64 Old = p ? LEN(p) + 1 : 0;

  if (!p || COUNT(p) != 1) { // of others too, or a constant: a copy
    char *q = NULL;
    if (New) {
      i64 *h = mem_zero(New * Size + 16);
      h[0] = 1;
      h[1] = New - 1;
      q = (char *)(h + 2);
      if (p) memcpy(q, p, (Old < New ? Old : New) * Size);
    }
    if (p) drop_array(p);
    *(void **)R = q;
    return 0;
  }
  if (New == 0) {
    mem_free(p - 16);
    *(void **)R = NULL;
    return 0;
  }
  if (room(New * Size + 16) != room(Old * Size + 16)) p = (char *)mem_resize(p - 16, New * Size + 16) + 16;
  LEN(p) = New - 1;
  if (New > Old) memset(p + Old * Size, 0, (New - Old) * Size);
  *(void **)R = p;
  return 0;
}

NATIVE(AnsiSetLength) { str_resize(P[0], INT(1)); return 0; }
NATIVE(UnicodeSetLength) {
  uint16_t *s = PTR(0), *New = NULL;
  i64 n = INT(1), Old = str_len(s);
  if (n > 0) {
    New = ustr_new(n);
    memcpy(New, s, 2 * (Old < n ? Old : n));
  }
  str_give(P[0], (char *)New);
  return 0;
}
NATIVE(Ansirefcount)    { char *s = STR(0); RET_INT(s ? COUNT(s) : 0) }
NATIVE(UnicodeRefcount) { char *s = STR(0); RET_INT(s ? COUNT(s) : 0) }

NATIVE(ClassNameOf) {
  void *Obj = PTR(0);
  str_text(R, Obj ? xm_classes[CLASS(Obj)].Name : "");
  return 0;
}

NATIVE(FreeMem)    { mem_free(PTR(0)); return 0; }
NATIVE(AllocMem)   { *(void **)R = mem_zero(INT(0) < 0 ? 0 : INT(0)); return 0; }
NATIVE(GetMem)     { *(void **)R = mem_get(INT(0) < 0 ? 0 : INT(0)); return 0; }
NATIVE(ReallocMem) { void *p = mem_resize(PTR(0), INT(1)); PTR(0) = p; *(void **)R = p; return 0; }
NATIVE(FillByte)   { if (INT(1) > 0) memset(PTR(0), *(u8 *)P[2], INT(1)); return 0; }
NATIVE(Move)       { if (INT(2) > 0) memmove(PTR(1), PTR(0), INT(2)); return 0; }

static void *mm_get(i64 n)             { return mem_get(n); }
static i64   mm_free(void *p)          { mem_free(p); return 0; }
static i64   mm_free_size(void *p, i64 n) { mem_free(p); return n; }
static void *mm_zero(i64 n)            { return mem_zero(n); }
static void *mm_resize(void **p, i64 n) { return *p = mem_resize(*p, n); }
NATIVE(GetMemoryManager) {
  void **m = R;
  memset(m, 0, 12 * sizeof(void *));
  m[1] = mm_get;
  m[2] = mm_free;
  m[3] = mm_free_size;
  m[4] = mm_zero;
  m[5] = mm_resize;
  return 0;
}

NATIVE(Ord) RET_INT(*(u8 *)P[0])
NATIVE(Chr) { *(u8 *)R = (u8)INT(0); return 0; }

NATIVE(Halt)     { self()->Halting = 1; return 1; }
NATIVE(HaltCode) { ExitCode = (int)INT(0); self()->Halting = 1; return 1; }

/* sorting: Compare is a callback into the program */

typedef i64 (*Compare)(void *a, void *b);

static void insertion_sort(char *Base, i64 Count, i64 Size, Compare Cmp, char *Temp) {
  for (i64 i = 1; i < Count; i++) {
    i64 j = i - 1;
    memcpy(Temp, Base + i * Size, Size);
    while (j >= 0 && Cmp(Base + j * Size, Temp) > 0) {
      memcpy(Base + (j + 1) * Size, Base + j * Size, Size);
      j--;
    }
    memcpy(Base + (j + 1) * Size, Temp, Size);
  }
}

NATIVE(ExpressMergeSort) {
  char *Base = PTR(0);
  i64 Count = INT(1), Size = INT(2), Width = 16, i;
  Compare Cmp = (Compare)PTR(3);
  if (Count <= 1) return 0;
  char *Temp = mem_get(Count * Size + Size), *From = Base, *To = Temp;
  for (i = 0; i < Count; i += Width)
    insertion_sort(Base + i * Size, i + Width < Count ? Width : Count - i, Size, Cmp, Temp + Count * Size);
  for (; Width < Count; Width *= 2) {
    for (i = 0; i < Count; i += 2 * Width) {
      i64 Mid = i + Width < Count ? i + Width : Count, End = i + 2 * Width < Count ? i + 2 * Width : Count;
      i64 a = i, b = Mid, k = i;
      if (Mid < End && Cmp(From + (Mid - 1) * Size, From + Mid * Size) > 0)
        while (a < Mid && b < End) {
          if (Cmp(From + a * Size, From + b * Size) <= 0) memcpy(To + k++ * Size, From + a++ * Size, Size);
          else                                           memcpy(To + k++ * Size, From + b++ * Size, Size);
        }
      memcpy(To + k * Size, From + a * Size, (Mid - a) * Size);
      k += Mid - a;
      memcpy(To + k * Size, From + b * Size, (End - b) * Size);
    }
    char *t = From; From = To; To = t;
  }
  if (From != Base) memcpy(Base, From, Count * Size);
  mem_free(Temp);
  return UNLIKELY(xr_callback_error) ? xr_after_native(0) : 0;
}

/* time. A date is the days since 1899-12-30 */

static i64 days_from(i64 y, i64 m, i64 d) { // since 1899-12-30
  y -= m <= 2;
  i64 Era = (y >= 0 ? y : y - 399) / 400, Yoe = y - Era * 400;
  i64 Doy = (153 * (m + (m > 2 ? -3 : 9)) + 2) / 5 + d - 1;
  return Era * 146097 + Yoe * 365 + Yoe / 4 - Yoe / 100 + Doy - 719468 + 25569;
}

static void date_from(i64 z, i64 *y, i64 *m, i64 *d) {
  z += 719468 - 25569;
  i64 Era = (z >= 0 ? z : z - 146096) / 146097, Doe = z - Era * 146097;
  i64 Yoe = (Doe - Doe / 1460 + Doe / 36524 - Doe / 146096) / 365;
  i64 Doy = Doe - (365 * Yoe + Yoe / 4 - Yoe / 100), Mp = (5 * Doy + 2) / 153;
  *d = Doy - (153 * Mp + 2) / 5 + 1;
  *m = Mp < 10 ? Mp + 3 : Mp - 9;
  *y = Yoe + Era * 400 + (*m <= 2);
}

static void time_from(double t, i64 *h, i64 *m, i64 *s, i64 *ms) {
  t = t < 0 ? trunc(t) - t : t - trunc(t);
  i64 n = (i64)(t * 86400000.0 + 0.5);
  if (n >= 86400000) n = 86399999;
  *h = n / 3600000; *m = n / 60000 % 60; *s = n / 1000 % 60; *ms = n % 1000;
}

static double now(void) {
  SYSTEMTIME t;
  GetLocalTime(&t);
  return days_from(t.year, t.month, t.day) + (t.hour * 3600000 + t.minute * 60000 + t.second * 1000 + t.ms) / 86400000.0;
}

NATIVE(GetTickCount) RET_INT(GetTickCount64())
NATIVE(MarkTime) {
  static i64 Frequency;
  i64 n;
  if (!Frequency) QueryPerformanceFrequency(&Frequency);
  QueryPerformanceCounter(&n);
  RET_DBL(n * 1000.0 / Frequency)
}
NATIVE(Now)            RET_DBL(now())
NATIVE(Date)           RET_DBL(floor(now()))
NATIVE(Time)           { double t = now(); RET_DBL(t - floor(t)) }
NATIVE(UnixTime)       RET_INT((i64)rint((now() - 25569) * 86400))
NATIVE(EncodeDate)     RET_DBL(days_from(INT(0), INT(1), INT(2)))
NATIVE(EncodeTime)     RET_DBL((INT(0) * 3600000 + INT(1) * 60000 + INT(2) * 1000 + INT(3)) / 86400000.0)
NATIVE(DecodeDate)     { date_from((i64)floor(DBL(0)), P[1], P[2], P[3]); return 0; }
NATIVE(DecodeTime)     { time_from(DBL(0), P[1], P[2], P[3], P[4]); return 0; }
NATIVE(DateTimeToUnix) RET_INT((i64)rint((DBL(0) - 25569) * 86400))
NATIVE(UnixToDateTime) RET_DBL(25569 + INT(0) / 86400.0)
NATIVE(Sleep)          { Sleep(INT(0) < 0 ? 0 : (uint32_t)INT(0)); return 0; }

NATIVE(FormatDateTime) {
  static const char *Months[] = {"January", "February", "March", "April", "May", "June", "July", "August",
                                 "September", "October", "November", "December"};
  static const char *Days[] = {"Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"};
  const char *f = STR(0);
  char Text[1024];
  int n = 0, AfterHour = 0;
  i64 y, m, d, h, mi, s, ms, Day = (i64)floor(DBL(1));
  date_from(Day, &y, &m, &d);
  time_from(DBL(1), &h, &mi, &s, &ms);
  for (i64 i = 0, Length = str_len(f); i < Length && n < 900;) {
    char c = f[i] | 0x20;
    int k = 1;
    if (f[i] == '"' || f[i] == '\'') {
      char q = f[i++];
      while (i < Length && f[i] != q && n < 900) Text[n++] = f[i++];
      i++;
      continue;
    }
    while (i + k < Length && (f[i + k] | 0x20) == c) k++;
    int Two = k >= 2 ? 2 : 1;
    switch (f[i] >= 'A' ? c : 0) {
      case 'y': n += print(Text + n, 100, k > 2 ? "%04lld" : "%02lld", k > 2 ? y : y % 100); break;
      case 'm':
        if (AfterHour)   n += print(Text + n, 100, "%0*lld", Two, mi);
        else if (k == 3) n += print(Text + n, 100, "%.3s", Months[m - 1]);
        else if (k > 3)  n += print(Text + n, 100, "%s", Months[m - 1]);
        else             n += print(Text + n, 100, "%0*lld", Two, m);
        break;
      case 'd':
        if (k == 3)     n += print(Text + n, 100, "%.3s", Days[((Day - 1) % 7 + 7) % 7]);
        else if (k > 3) n += print(Text + n, 100, "%s", Days[((Day - 1) % 7 + 7) % 7]);
        else            n += print(Text + n, 100, "%0*lld", Two, d);
        break;
      case 'h': n += print(Text + n, 100, "%0*lld", Two, h); break;
      case 'n': n += print(Text + n, 100, "%0*lld", Two, mi); break;
      case 's': n += print(Text + n, 100, "%0*lld", Two, s); break;
      case 'z': n += print(Text + n, 100, "%0*lld", k >= 3 ? 3 : 1, ms); break;
      default:
        for (int j = 0; j < k; j++) Text[n++] = f[i + j];
        i += k;
        continue; // it may still be after the hour
    }
    AfterHour = c == 'h';
    i += k;
  }
  str_give(R, str_make(Text, n));
  return 0;
}

/* numbers as text */

static void int_text(void *Var, i64 v) {
  char Text[24], *p = Text + sizeof(Text);
  u64 n = v < 0 ? 0 - (u64)v : (u64)v;
  do *--p = '0' + n % 10; while (n /= 10);
  if (v < 0) *--p = '-';
  str_give(Var, str_make(p, Text + sizeof(Text) - p));
}

// 15 digits, and an exponent when there are more than those in front of the
// point, or more than 4 zeros after it
static int double_text(char *Out, double v) {
  char Text[40], *o = Out;
  if (v != v) return print(Out, 8, "Nan");
  if (v > DBL_MAX) return print(Out, 8, "+Inf");
  if (v < -DBL_MAX) return print(Out, 8, "-Inf");
  if (v == 0) { Out[0] = '0'; return 1; }
  print(Text, sizeof(Text), "%.14e", v); // [-]d.dddde[+-]xx
  char *p = Text;
  if (*p == '-') *o++ = *p++;
  char Digits[16];
  Digits[0] = p[0];
  memcpy(Digits + 1, p + 2, 14);
  int n = 15, e = 0, Sign = p[17] == '-';
  for (p += 18; *p; p++) e = e * 10 + *p - '0';
  if (Sign) e = -e;
  while (n > 1 && Digits[n - 1] == '0') n--;
  if (e >= 15 || e < -5) {
    *o++ = Digits[0];
    if (n > 1) { *o++ = '.'; memcpy(o, Digits + 1, n - 1); o += n - 1; }
    o += print(o, 8, "E%d", e);
  } else if (e < 0) {
    *o++ = '0'; *o++ = '.';
    while (++e < 0) *o++ = '0';
    memcpy(o, Digits, n); o += n;
  } else {
    for (int i = 0; i <= e || i < n; i++) {
      if (i == e + 1) *o++ = '.';
      *o++ = i < n ? Digits[i] : '0';
    }
  }
  return (int)(o - Out);
}

NATIVE(IntToStr)   { int_text(R, INT(0)); return 0; }
NATIVE(UIntToStr)  { char Text[24]; str_give(R, str_make(Text, print(Text, 24, "%llu", INT(0)))); return 0; }
NATIVE(FloatToStr) { char Text[64]; str_give(R, str_make(Text, double_text(Text, DBL(0)))); return 0; }
NATIVE(PtrToStr)   { char Text[24]; str_give(R, str_make(Text, print(Text, 24, "%016llX", INT(0)))); return 0; }
NATIVE(IntToHex)   {
  char Text[80];
  int n = INT(1) < 0 ? 0 : INT(1) > 64 ? 64 : (int)INT(1);
  str_give(R, str_make(Text, print(Text, 80, "%0*llX", n, INT(0))));
  return 0;
}

// As Pascal reads one: $FF, 0xFF, &17 and %101 too
static int parse_int(const char *s, i64 *Value) {
  int Base = 10, Neg = 0, Any = 0;
  u64 v = 0;
  if (!s) return 0;
  while (*s == ' ' || *s == '\t') s++;
  if (*s == '-' || *s == '+') Neg = *s++ == '-';
  if (*s == '$') { Base = 16; s++; }
  else if (*s == '&') { Base = 8; s++; }
  else if (*s == '%') { Base = 2; s++; }
  else if (*s == '0' && (s[1] | 0x20) == 'x') { Base = 16; s += 2; }
  else if ((*s | 0x20) == 'x') { Base = 16; s++; }
  for (; *s; s++, Any = 1) {
    int d = *s >= '0' && *s <= '9' ? *s - '0' : (*s | 0x20) >= 'a' && (*s | 0x20) <= 'z' ? (*s | 0x20) - 'a' + 10 : 99;
    if (d >= Base) return 0;
    if (v > (~(u64)0 - d) / Base) return 0;
    v = v * Base + d;
  }
  if (!Any || (Base == 10 && v > (u64)INT64_MAX + Neg)) return 0;
  *Value = Neg ? (i64)(0 - v) : (i64)v;
  return 1;
}

static int parse_double(const char *s, double *Value) {
  char *End;
  if (!s) return 0;
  while (*s == ' ') s++;
  const char *p = s + (*s == '-' || *s == '+');
  if (!((*p >= '0' && *p <= '9') || *p == '.') || (p[1] | 0x20) == 'x') return 0;
  *Value = strtod(s, &End);
  while (*End == ' ') End++;
  return End != s && !*End;
}

NATIVE(StrToInt)      { i64 v = 0; if (!parse_int(STR(0), &v)) v = 0; RET_INT(v) }
NATIVE(StrToIntDef)   { i64 v; if (!parse_int(STR(0), &v)) v = INT(1); RET_INT(v) }
NATIVE(StrToFloat)    { double v; if (!parse_double(STR(0), &v)) v = 0; RET_DBL(v) }
NATIVE(StrToFloatDef) { double v; if (!parse_double(STR(0), &v)) v = DBL(1); RET_DBL(v) }

static char *str_map(const char *s, char First, char Last, int Add) {
  i64 n = str_len(s);
  char *r = str_make(s, n);
  for (i64 i = 0; i < n; i++)
    if (r[i] >= First && r[i] <= Last) r[i] += Add;
  return r;
}
NATIVE(Lowercase)  { str_give(R, str_map(STR(0), 'A', 'Z', 32)); return 0; }
NATIVE(Uppercase)  { str_give(R, str_map(STR(0), 'a', 'z', -32)); return 0; }
NATIVE(Capitalize) {
  char *r = str_map(STR(0), 'A', 'Z', 32);
  for (i64 i = 0; i < str_len(r); i++)
    if ((i == 0 || r[i - 1] == ' ') && r[i] >= 'a' && r[i] <= 'z') r[i] -= 32;
  str_give(R, r);
  return 0;
}
NATIVE(StrCompare) {
  const char *a = STR(0), *b = STR(1);
  i64 na = str_len(a), nb = str_len(b);
  int c = na && nb ? memcmp(a, b, na < nb ? na : nb) : 0;
  RET_INT(c ? c : na - nb)
}

static char *pad(char *s, i64 Width) { // to the left, takes the reference
  i64 n = str_len(s);
  if (n >= Width) return s;
  char *r = str_new(Width);
  memset(r, ' ', Width - n);
  memcpy(r + Width - n, s, n);
  drop(s);
  return r;
}
NATIVE(PadLeft)     { char *s = STR(0); keep(s); str_give(R, pad(s, INT(1))); return 0; }
NATIVE(FormatFixed) {
  char Text[512];
  i64 d = INT(2);
  int n = print(Text, sizeof(Text), "%.*f", (int)(d < 0 ? 0 : d > 100 ? 100 : d), DBL(0));
  str_give(R, pad(str_make(Text, n), INT(1)));
  return 0;
}

// One value by a Pascal format: %[-][width][.precision]type
static char *format(const char *f, int Type, i64 Int, double Float, const char *Text) {
  char Out[1200];
  int n = 0;
  for (i64 i = 0, Length = str_len(f); i < Length && n < 600; i++) {
    char Spec[32] = "%";
    int k = 1;
    if (f[i] != '%') { Out[n++] = f[i]; continue; }
    if (f[++i] == '%') { Out[n++] = '%'; continue; }
    while (i < Length && k < 20 && (f[i] == '-' || f[i] == '.' || (f[i] >= '0' && f[i] <= '9'))) Spec[k++] = f[i++];
    char c = f[i] | 0x20;
    if (Type == 'd' && c == 'x')      { memcpy(Spec + k, "llX", 4); n += print(Out + n, 500, Spec, Int); }
    else if (Type == 'd')             { memcpy(Spec + k, c == 'u' ? "llu" : "lld", 4); n += print(Out + n, 500, Spec, Int); }
    else if (Type == 's')             { memcpy(Spec + k, "s", 2); int m = print(Out + n, 500, Spec, Text ? Text : ""); n += m < 500 ? m : 499; }
    else if (c == 'g' && k == 1)      n += double_text(Out + n, Float);
    else {
      if (c == 'n' || c == 'm') c = 'f';
      if (k == 1 && c == 'f') { memcpy(Spec + k, ".2", 2); k += 2; }
      Spec[k] = c == 'e' ? 'E' : c == 'g' ? 'G' : 'f';
      Spec[k + 1] = 0;
      n += print(Out + n, 500, Spec, Float);
    }
  }
  return str_make(Out, n);
}
NATIVE(FormatInt) { str_give(R, format(STR(0), 'd', INT(1), 0, NULL)); return 0; }
NATIVE(FormatStr) { str_give(R, format(STR(0), 's', 0, 0, STR(1))); return 0; }

// With a `%` a format, else a picture: 0.00, #,##0.0
NATIVE(FormatFloat) {
  const char *f = STR(0);
  i64 Length = str_len(f), i;
  double v = DBL(1);
  char Digits[400], Out[1000];
  int HasPercent = 0, Point = 0, Needed = 0, Most = 0, Whole = 0, Comma = 0, n = 0, First = 1;
  for (i = 0; i < Length; i++) {
    if (f[i] == '%') HasPercent = 1;
    if (f[i] == '.') Point = 1;
    if (f[i] == ',') Comma = 1;
    if (f[i] == '0' || f[i] == '#') {
      if (Point) { Most++; if (f[i] == '0') Needed = Most; }
      else if (f[i] == '0' || Whole) Whole++;
    }
  }
  if (HasPercent) { str_give(R, format(f, 'f', 0, v, NULL)); return 0; }
  if (Most > 60) Most = 60;
  print(Digits, sizeof(Digits), "%.*f", Most, v < 0 ? -v : v);
  char *Dot = Digits;
  while (*Dot && *Dot != '.') Dot++;
  char *End = Dot + strlen(Dot);
  while (End > Dot + 1 + Needed && End[-1] == '0') End--;
  if (End == Dot + 1) End = Dot;
  int Before = (int)(Dot - Digits);
  if (Before == 1 && Digits[0] == '0') Before = 0;
  int Zero = 1;
  for (char *p = Digits; p < End; p++) if (*p != '0' && *p != '.') Zero = 0;
  for (i = 0; i < Length && n < 500; i++) {
    if (f[i] == ',') continue;
    if (f[i] != '0' && f[i] != '#' && f[i] != '.') { Out[n++] = f[i]; continue; }
    if (!First) continue;
    First = 0;
    if (v < 0 && !Zero) Out[n++] = '-';
    int Count = Before > Whole ? Before : Whole;
    for (int k = Count; k > 0; k--) {
      Out[n++] = k > Before ? '0' : Dot[-k];
      if (Comma && k > 1 && (k - 1) % 3 == 0) Out[n++] = ',';
    }
    for (char *p = Dot; p < End; p++) Out[n++] = *p;
  }
  str_give(R, str_make(Out, n));
  return 0;
}

/* random numbers: splitmix64. RandSeed starts them */

i64 xn_RandSeed;
static i64 RandUsed = -1;
static u64 RandState;

static u64 random(void) {
  if (UNLIKELY((int32_t)xn_RandSeed != RandUsed)) {
    RandUsed  = (int32_t)xn_RandSeed;
    RandState = (u64)RandUsed * 0x9E3779B97F4A7C15u;
  }
  u64 z = RandState += 0x9E3779B97F4A7C15u;
  z = (z ^ z >> 30) * 0xBF58476D1CE4E5B9u;
  z = (z ^ z >> 27) * 0x94D049BB133111EBu;
  return z ^ z >> 31;
}
NATIVE(RandInt) {
  i64 Low = INT(0), High = INT(1);
  if (High <= Low) RET_INT(Low)
  u64 Range = (u64)High - (u64)Low + 1;
  RET_INT(Range ? (i64)((u64)Low + (u64)((unsigned __int128)random() * Range >> 64)) : (i64)random())
}
NATIVE(RandomFloat) RET_DBL((random() >> 11) * 0x1p-53)

/* mathematics */

static i64 to_int(double v) { return v >= -0x1p63 && v < 0x1p63 ? (i64)v : INT64_MIN; }

NATIVE(Sin)      RET_DBL(sin(DBL(0)))
NATIVE(Cos)      RET_DBL(cos(DBL(0)))
NATIVE(Tan)      RET_DBL(tan(DBL(0)))
NATIVE(ArcTan)   RET_DBL(atan(DBL(0)))
NATIVE(ArcSin)   RET_DBL(asin(DBL(0)))
NATIVE(ArcCos)   RET_DBL(acos(DBL(0)))
NATIVE(ArcTan2)  RET_DBL(atan2(DBL(0), DBL(1)))
NATIVE(Sqrt)     RET_DBL(__builtin_sqrt(DBL(0)))
NATIVE(Ln)       RET_DBL(log(DBL(0)))
NATIVE(Exp)      RET_DBL(exp(DBL(0)))
NATIVE(Frac)     RET_DBL(DBL(0) - trunc(DBL(0)))
NATIVE(Power)    RET_DBL(pow(DBL(0), DBL(1)))
NATIVE(Trunc)    RET_INT(to_int(DBL(0)))
NATIVE(Floor)    RET_INT(to_int(floor(DBL(0))))
NATIVE(Ceil)     RET_INT(to_int(ceil(DBL(0))))
NATIVE(Round)    RET_INT(to_int(rint(DBL(0))))
NATIVE(RoundTo)  {
  double Unit = 1, Base = INT(1) > 0 ? 0.1 : 10;
  for (i64 i = INT(1) < 0 ? -INT(1) : INT(1); i > 0; i >>= 1, Base *= Base)
    if (i & 1) Unit *= Base;
  RET_DBL(rint(DBL(0) / Unit) * Unit)
}

/* files. Paths are UTF-8 */

#define NO_FILE ((HANDLE)(i64)-1)

static HANDLE file_open(const char *Path, int Write) {
  uint16_t *w = wide(Path);
  HANDLE h = CreateFileW(w, Write == 2 ? 4 : Write ? 0x40000000 : 0x80000000, 3, NULL, Write == 2 ? 4 : Write ? 2 : 3, 0x80, NULL);
  mem_free(w);
  return h;
}

static uint32_t file_attributes(const char *Path) {
  uint16_t *w = wide(Path);
  uint32_t a = GetFileAttributesW(w);
  mem_free(w);
  return a;
}

static int file_put(const char *Path, const char *Text, int Mode) {
  HANDLE h = file_open(Path, Mode);
  if (h == NO_FILE) return 0;
  i64 Done = 0, Length = str_len(Text);
  int Ok = 1;
  while (Done < Length && Ok) {
    uint32_t n = 0;
    Ok = WriteFile(h, Text + Done, Length - Done > 1 << 30 ? 1 << 30 : (uint32_t)(Length - Done), &n, NULL) && n;
    Done += n;
  }
  CloseHandle(h);
  return Ok;
}

NATIVE(FileExists)      { uint32_t a = file_attributes(STR(0)); RET_BOOL(a != ~0u && !(a & 16)) }
NATIVE(DirectoryExists) { uint32_t a = file_attributes(STR(0)); RET_BOOL(a != ~0u && (a & 16)) }
NATIVE(DeleteFile)      { uint16_t *w = wide(STR(0)); int Ok = DeleteFileW(w); mem_free(w); RET_BOOL(Ok != 0) }
NATIVE(GetFileSize) {
  i64 n = -1;
  HANDLE h = file_open(STR(0), 0);
  if (h != NO_FILE) { if (!GetFileSizeEx(h, &n)) n = -1; CloseHandle(h); }
  RET_INT(n)
}
NATIVE(ReadFile) {
  HANDLE h = file_open(STR(0), 0);
  char *s = NULL;
  i64 n = 0, Done = 0;
  if (h != NO_FILE) {
    if (GetFileSizeEx(h, &n) && n > 0) {
      s = str_new(n);
      while (Done < n) {
        uint32_t k = 0;
        if (!ReadFile(h, s + Done, n - Done > 1 << 30 ? 1 << 30 : (uint32_t)(n - Done), &k, NULL) || !k) break;
        Done += k;
      }
      if (Done < n) str_resize(&s, Done);
    }
    CloseHandle(h);
  }
  str_give(R, s);
  return 0;
}
NATIVE(WriteFile)  RET_BOOL(file_put(STR(0), STR(1), 1))
NATIVE(AppendFile) RET_BOOL(file_put(STR(0), STR(1), 2))

// Text from Windows
static char *utf8(const uint16_t *s, i64 Length) {
  char *r = str_new(3 * Length + 1), *o = r;
  for (i64 i = 0; i < Length; i++) {
    uint32_t c = s[i];
    if (c >= 0xD800 && c < 0xDC00 && i + 1 < Length) c = 0x10000 + ((c - 0xD800) << 10) + (s[++i] - 0xDC00);
    if (c < 0x80) *o++ = c;
    else {
      if (c < 0x800) *o++ = 0xC0 | c >> 6;
      else {
        if (c < 0x10000) *o++ = 0xE0 | c >> 12;
        else { *o++ = 0xF0 | c >> 18; *o++ = 0x80 | (c >> 12 & 0x3F); }
        *o++ = 0x80 | (c >> 6 & 0x3F);
      }
      *o++ = 0x80 | (c & 0x3F);
    }
  }
  str_resize(&r, o - r);
  return r;
}

static i64 wide_len(const uint16_t *s) { i64 n = 0; while (s[n]) n++; return n; }

#define WIDE_MAX 32768

NATIVE(GetCurrentDir) {
  uint16_t *w = mem_get(2 * WIDE_MAX);
  str_give(R, utf8(w, GetCurrentDirectoryW(WIDE_MAX, w)));
  mem_free(w);
  return 0;
}
NATIVE(ExpandFileName) {
  uint16_t *w = wide(STR(0)), *Full = mem_get(2 * WIDE_MAX);
  uint32_t n = GetFullPathNameW(w, WIDE_MAX, Full, NULL);
  str_give(R, n && n < WIDE_MAX ? utf8(Full, n) : NULL);
  mem_free(w);
  mem_free(Full);
  return 0;
}
// With each name as the disk has it, for files that are found in any letter case
NATIVE(RealFileName) {
  struct { uint32_t Head[11]; uint16_t Name[260], Short[14]; uint32_t Room[4]; } Info;
  uint16_t *w = wide(STR(0));
  i64 n = wide_len(w), Start = 0;
  if (n > 1 && w[1] == ':') { if (w[0] >= 'a' && w[0] <= 'z') w[0] -= 32; Start = 3; }
  for (i64 i = Start; i <= n; i++) {
    if (i < n && w[i] != '\\' && w[i] != '/') continue;
    uint16_t c = w[i];
    if (i > Start) {
      w[i] = 0;
      HANDLE h = FindFirstFileW(w, &Info);
      if (h != NO_FILE) {
        if (wide_len(Info.Name) == i - Start) memcpy(w + Start, Info.Name, 2 * (i - Start));
        FindClose(h);
      }
      w[i] = c;
    }
    Start = i + 1;
  }
  str_give(R, utf8(w, n));
  mem_free(w);
  return 0;
}
NATIVE(RenameFile) {
  uint16_t *a = wide(STR(0)), *b = wide(STR(1));
  int Ok = MoveFileExW(a, b, 0);
  mem_free(a);
  mem_free(b);
  RET_BOOL(Ok != 0)
}
NATIVE(CreateDir) { uint16_t *w = wide(STR(0)); int Ok = CreateDirectoryW(w, NULL); mem_free(w); RET_BOOL(Ok != 0) }
// In seconds, -1 without the file
NATIVE(FileAge) {
  FILETIME t;
  i64 Age = -1;
  HANDLE h = file_open(STR(0), 0);
  if (h != NO_FILE) {
    if (GetFileTime(h, NULL, NULL, &t)) Age = (i64)(((u64)t.high << 32 | t.low) / 10000000) - 11644473600;
    CloseHandle(h);
  }
  RET_INT(Age)
}
NATIVE(GetEnvironmentVariable) {
  uint16_t *w = wide(STR(0)), *Value = mem_get(2 * WIDE_MAX);
  uint32_t n = GetEnvironmentVariableW(w, Value, WIDE_MAX);
  str_give(R, n && n < WIDE_MAX ? utf8(Value, n) : NULL);
  mem_free(w);
  mem_free(Value);
  return 0;
}
NATIVE(GetProcessID) RET_INT(GetCurrentProcessId())

// The arguments of the program: by the rules that Microsoft's C library has. A host
// (the JIT) can give its own instead.
static char **ProgramArgs;
static i64    ProgramArgCount = -1;

static void read_args(void) {
  if (ProgramArgCount >= 0) return;
  uint16_t *s = GetCommandLineW(), *w = mem_get(2 * wide_len(s) + 2);
  i64 Count = 0;
  ProgramArgs = NULL;
  for (;;) {
    while (*s == ' ' || *s == '\t') s++;
    if (!*s) break;
    i64 n = 0;
    int Quoted = 0;
    for (; *s && (Quoted || (*s != ' ' && *s != '\t')); s++) {
      i64 k = 0;
      if (Count > 0)
        while (s[k] == '\\') k++;
      if (s[k] == '"') { // \\ is one and \" a quote, in front of one
        for (i64 i = 0; i < k / 2; i++) w[n++] = '\\';
        s += k;
        if (k & 1) w[n++] = '"'; else Quoted = !Quoted;
      } else {
        for (i64 i = 0; i < k; i++) w[n++] = '\\';
        if (k) s += k - 1; else w[n++] = *s;
      }
    }
    ProgramArgs = mem_resize(ProgramArgs, (Count + 1) * sizeof(char *));
    ProgramArgs[Count++] = utf8(w, n);
  }
  mem_free(w);
  ProgramArgCount = Count;
}
void xr_set_args(i64 Count, const char **Args) {
  ProgramArgs     = mem_get((Count + 1) * sizeof(char *));
  ProgramArgCount = Count;
  for (i64 i = 0; i < Count; i++) ProgramArgs[i] = str_make(Args[i], strlen(Args[i]));
}
NATIVE(ParamCount) { read_args(); RET_INT(ProgramArgCount - 1) }
NATIVE(ParamStr) {
  i64 i = INT(0);
  read_args();
  char *s = i >= 0 && i < ProgramArgCount ? ProgramArgs[i] : NULL;
  if (i == 0) { // the file, however it was started
    uint16_t *w = mem_get(2 * WIDE_MAX);
    s = utf8(w, GetModuleFileNameW(NULL, w, WIDE_MAX));
    mem_free(w);
  } else keep(s);
  str_give(R, s);
  return 0;
}

// Runs a program with the rest of a command line, and waits. Its exit code, or -1
NATIVE(ExecuteProcess) {
  struct { uint32_t Size; void *a[3]; uint32_t b[8]; uint16_t c[2]; void *d[4]; } Info = {104};
  struct { HANDLE Process, Thread; uint32_t a[2]; } Started;
  char *Line = NULL, *Quote = str_make("\"", 1), *Space = str_make("\" ", 2);
  uint32_t Code = 0;
  i64 Result = -1;
  xr_str_cat(&Line, Quote, STR(0));
  xr_str_cat(&Line, Line, Space);
  xr_str_cat(&Line, Line, STR(1));
  uint16_t *w = wide(Line);
  EnterCriticalSection(&OutLock); // what is written before it comes before it
  out_flush();
  LeaveCriticalSection(&OutLock);
  if (CreateProcessW(NULL, w, NULL, NULL, 1, 0, NULL, NULL, &Info, &Started)) {
    WaitForSingleObject(Started.Process, ~0u);
    if (GetExitCodeProcess(Started.Process, &Code)) Result = Code;
    CloseHandle(Started.Process);
    CloseHandle(Started.Thread);
  }
  mem_free(w);
  drop(Line);
  drop(Quote);
  drop(Space);
  RET_INT(Result)
}

static i64 name_start(const char *s) {
  i64 n = str_len(s);
  while (n > 0 && s[n - 1] != '\\' && s[n - 1] != '/' && s[n - 1] != ':') n--;
  return n;
}
NATIVE(ExtractFilePath) { char *s = STR(0); str_give(R, str_make(s, name_start(s))); return 0; }
NATIVE(ExtractFileName) { char *s = STR(0); i64 n = name_start(s); str_give(R, str_make(s + n, str_len(s) - n)); return 0; }
NATIVE(ExtractFileExt)  {
  char *s = STR(0);
  i64 n = str_len(s), First = name_start(s);
  while (n > First && s[n - 1] != '.') n--;
  str_give(R, n > First ? str_make(s + n - 1, str_len(s) - n + 1) : NULL);
  return 0;
}
NATIVE(WriteNoLn) { out(STR(0), str_len(STR(0)), 0); return 0; }
NATIVE(WriteError) { // unbuffered, and behind what is written already
  char *s = STR(0);
  uint32_t n;
  EnterCriticalSection(&OutLock);
  out_flush();
  if (s) WriteFile(GetStdHandle((uint32_t)-12), s, (uint32_t)str_len(s), &n, NULL);
  LeaveCriticalSection(&OutLock);
  return 0;
}

/* threads and locks */

NATIVE(ThreadJoin)    { WaitForSingleObject(PTR(0), ~0u); RET_U32(CloseHandle(PTR(0))) }
NATIVE(ThreadSuspend) RET_U32(SuspendThread(PTR(0)))
NATIVE(ThreadResume)  RET_U32(ResumeThread(PTR(0)))
NATIVE(ThreadClose)   RET_U32(CloseHandle(PTR(0)))
NATIVE(ThreadID)      RET_INT(GetCurrentThreadId())
NATIVE(CSInit)        { CRITICAL_SECTION *c = mem_zero(sizeof(*c)); InitializeCriticalSection(c); *(void **)R = c; return 0; }
NATIVE(CSLock)        { EnterCriticalSection(PTR(0)); return 0; }
NATIVE(CSUnlock)      { LeaveCriticalSection(PTR(0)); return 0; }
NATIVE(CSDestroy)     { if (PTR(0)) DeleteCriticalSection(PTR(0)); mem_free(PTR(0)); PTR(0) = NULL; return 0; }

#define ATOMIC(Bits, T) \
  NATIVE(InterlockedIncrement##Bits)       { *(T *)R = __atomic_add_fetch((T *)P[0], 1, __ATOMIC_SEQ_CST); return 0; } \
  NATIVE(InterlockedDecrement##Bits)       { *(T *)R = __atomic_sub_fetch((T *)P[0], 1, __ATOMIC_SEQ_CST); return 0; } \
  NATIVE(InterlockedExchange##Bits)        { *(T *)R = __atomic_exchange_n((T *)P[0], *(T *)P[1], __ATOMIC_SEQ_CST); return 0; } \
  NATIVE(InterlockedExchangeAdd##Bits)     { *(T *)R = __atomic_fetch_add((T *)P[0], *(T *)P[1], __ATOMIC_SEQ_CST); return 0; } \
  NATIVE(InterlockedCompareExchange##Bits) { T Old = *(T *)P[2]; \
    __atomic_compare_exchange_n((T *)P[0], &Old, *(T *)P[1], 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST); *(T *)R = Old; return 0; } \
  NATIVE(AtomicAdd##Bits)                  { *(T *)R = __atomic_add_fetch((T *)P[0], *(T *)P[1], __ATOMIC_SEQ_CST); return 0; }
ATOMIC(32, int32_t)
ATOMIC(64, i64)

// (p, res: Pointer; size: Int)
NATIVE(AtomicLoad) {
  void *p = PTR(0), *r = PTR(1);
  switch (INT(2)) {
    case 1: *(u8 *)r       = __atomic_load_n((u8 *)p, __ATOMIC_SEQ_CST); break;
    case 2: *(uint16_t *)r = __atomic_load_n((uint16_t *)p, __ATOMIC_SEQ_CST); break;
    case 4: *(uint32_t *)r = __atomic_load_n((uint32_t *)p, __ATOMIC_SEQ_CST); break;
    case 8: *(u64 *)r      = __atomic_load_n((u64 *)p, __ATOMIC_SEQ_CST); break;
  }
  return 0;
}
// (p, value, res: Pointer; size: Int)
NATIVE(AtomicExchange) {
  void *p = PTR(0), *v = PTR(1), *r = PTR(2);
  switch (INT(3)) {
    case 1: *(u8 *)r       = __atomic_exchange_n((u8 *)p, *(u8 *)v, __ATOMIC_SEQ_CST); break;
    case 2: *(uint16_t *)r = __atomic_exchange_n((uint16_t *)p, *(uint16_t *)v, __ATOMIC_SEQ_CST); break;
    case 4: *(uint32_t *)r = __atomic_exchange_n((uint32_t *)p, *(uint32_t *)v, __ATOMIC_SEQ_CST); break;
    case 8: *(u64 *)r      = __atomic_exchange_n((u64 *)p, *(u64 *)v, __ATOMIC_SEQ_CST); break;
  }
  return 0;
}
// (p, expected, value: Pointer; size: Int): Bool
#define CAS(T) { T Old = *(T *)PTR(1); RET_BOOL(__atomic_compare_exchange_n((T *)PTR(0), &Old, *(T *)PTR(2), 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)) }
NATIVE(AtomicCAS) {
  switch (INT(3)) {
    case 1: CAS(u8)
    case 2: CAS(uint16_t)
    case 4: CAS(uint32_t)
    case 8: CAS(u64)
  }
  RET_BOOL(0)
}

NATIVE(LoadLib) RET_INT((i64)load_library(STR(0)))
NATIVE(FreeLib) { FreeLibrary(PTR(0)); return 0; }
NATIVE(GetProc) RET_INT((i64)GetProcAddress(PTR(0), STR(1) ? STR(1) : ""))

/* sockets and serial ports: not yet */

#define MISSING(Name) NATIVE(Name) { raise(E_GENERIC, #Name " is not in the runtime yet", 0); return 1; }
MISSING(fpSocket) MISSING(fpConnect) MISSING(fpBind) MISSING(fpListen) MISSING(fpAccept) MISSING(fpRecv)
MISSING(fpRecvFrom) MISSING(fpSend) MISSING(fpSendTo) MISSING(fpClose) MISSING(fpSetSockOpt) MISSING(fpGetSockOpt)
MISSING(fpSelect) MISSING(fpShutdown)
MISSING(SerOpen) MISSING(SerClose) MISSING(SerSetParams) MISSING(SerRead) MISSING(SerWrite) MISSING(SerSync)
MISSING(SerFlushOutput)
NATIVE(htons) { *(uint16_t *)R = __builtin_bswap16(*(uint16_t *)P[0]); return 0; }
NATIVE(ntohs) { *(uint16_t *)R = __builtin_bswap16(*(uint16_t *)P[0]); return 0; }
NATIVE(htonl) RET_U32(__builtin_bswap32(*(uint32_t *)P[0]))
NATIVE(ntohl) RET_U32(__builtin_bswap32(*(uint32_t *)P[0]))

/* ---- start and end ------------------------------------------------------ */

__attribute__((used)) int _fltused = 1; // the linker wants to see that floats are used

// It was stopped, and the program cannot handle it: nobody calls the code that did it,
// or it is not a kind of error that has a class. Says where, in addresses as lld-link's
// /map gives them.
static int32_t crashed(void *Info) {
  Record *r = *(Record **)Info;
  char Text[128], *Base = GetModuleHandleW(NULL);
  void *Stack[32];
  int n = RtlCaptureStackBackTrace(0, 32, Stack, NULL), Found = 0;
  if (r->Code == ACCESS_VIOLATION)
    print(Text, sizeof(Text), "Fatal: access violation %s %p, at %llx\r\n", r->Info[0] ? "writing" : "reading", (void *)r->Info[1], (char *)r->Address - Base);
  else
    print(Text, sizeof(Text), "Fatal: error %X at %llx\r\n", r->Code, (char *)r->Address - Base);
  out_text(Text);
  for (int i = 0; i < n; i++) {
    if (Stack[i] == r->Address) Found = 1;
    if (!Found) continue;
    print(Text, sizeof(Text), "  %llx\r\n", (char *)Stack[i] - Base);
    out_text(Text);
  }
  out_flush();
  ExitProcess(r->Code);
  return 1;
}

static uint32_t program(void *Unused) {
  Thread *t = self();
  thread_enter(t);
  if (call_main()) xr_unhandled();
  while (cycle_collect() > 0); // again after a find: it may have held more
  thread_leave(t);
  out_flush();
  return ExitCode;
}

// Once, before all else
void xr_setup(void) {
  if (TlsSlot) return;
  TlsSlot = TlsAlloc();
  if (!TlsSlot) TlsSlot = TlsAlloc(); // 0 stands for none
  InitializeCriticalSection(&Lock);
  InitializeCriticalSection(&OutLock);
  OutFile   = GetStdHandle((uint32_t)-11);
  OutDirect = GetFileType(OutFile) == 2;
  if (OutDirect) SetConsoleOutputCP(65001);
}

// Runs the program, and gives its exit code. Its variables keep their values, for
// one that a host has in memory: it can still be called. Once per module.
int xr_run(void) {
  xr_setup();
  xm_init();
  return program(NULL);
}

/* ---- a program in the memory of its host --------------------------------- */

// What the program's threads are asked for. It is looked at in every loop, if the
// compiler was told to do so (TEmitOptions.Interruptible)
enum { ASK_PAUSE = 1, ASK_STOP = 2, ASK_THREAD = 4 };
volatile int xr_ask;

void xr_ask_for(int What, int Wanted) {
  if (Wanted) __atomic_or_fetch(&xr_ask, What, __ATOMIC_SEQ_CST);
  else        __atomic_and_fetch(&xr_ask, ~What, __ATOMIC_SEQ_CST);
}

COLD int xr_poll(void) {
  Thread *t = self();
  while ((xr_ask & ASK_PAUSE) && !(xr_ask & ASK_STOP) && !t->NoPause && !t->StopMe) Sleep(1);
  if ((xr_ask & ASK_STOP) || t->StopMe) t->Halting = 2;
  return t->Halting;
}

// Of a host, first
void xr_prepare(void) { xr_setup(); KeepTemplates = 1; xm_init(); }

// Then this, once: its exit code. Or not at all, only to call its routines
int xr_run_prepared(void) { ExitCode = 0; return program(NULL); }

// Runs one routine: 0, or 1 when it raised (that has been told) or was stopped.
// Own, if given, is where the thread is kept meanwhile, for xr_stop_thread
int xr_call(Routine Func, void **Args, i64 Count, void **Refs, void **Own) {
  void *Save[2];
  enter_callback(Save);
  Thread *t = self();
  int NoPause = t->NoPause;
  t->Halting = 0;
  t->NoPause = 1;
  if (Own) *Own = t;
  int Failed = call_script(thunk_of(Func), Args, Count, Refs);
  if (Failed) xr_unhandled();
  if (Own) *Own = NULL;
  t->NoPause = NoPause;
  t->StopMe  = 0;
  leave_callback(Save);
  if (!xr_host.Output) { EnterCriticalSection(&OutLock); out_flush(); LeaveCriticalSection(&OutLock); }
  return Failed;
}

void xr_stop_thread(void **Own) {
  Thread *t = *Own;
  if (!t) return;
  t->StopMe = 1;
  xr_ask_for(ASK_THREAD, 1);
}

// Runs a routine of the host's
int xr_host_call(void *Func, void **Params, void *Result) {
  int Failed = xr_host.Call(xr_host.Data, Func, Params, Result);
  if (UNLIKELY(xr_ask != 0) && xr_poll()) return 1; // it took a while, or was what stops the program
  return Failed;
}

// The host calls a method of the program. No error goes through the host's code: it
// is told, and the program ends with it
typedef struct { Routine Func; i64 Count; void **Refs; void *Owner; } Method;
void xr_event(Method *m, void **Args, i64 Count) {
  if (xr_call(m->Func, Args, Count, m->Refs, NULL)) xr_ask_for(ASK_STOP, 1);
}

// From xr_host.Call: the exception that the program gets
void xr_host_raise(const char *Text, i64 Length) {
  raise_text(E_GENERIC, str_make(Text, Length), 0);
}

// An object as its constructor finds it
void *xr_host_object(i64 ClassID, i64 Size) { return xr_new(ClassID, Size); }

// The host frees the program: no thread is in it any more
void xr_close(void) {
  if (!TlsSlot) return;
  Thread *t = TlsGetValue(TlsSlot);
  if (t) { if (t->Current) xr_unset_exception(); free(t); }
  for (int i = 0; i < E_COUNT; i++)
    if (Templates[i]) { void *Obj = Templates[i]; Templates[i] = NULL; xr_decref_obj(&Obj); }
  if (ProgramArgs) {
    for (i64 i = 0; i < ProgramArgCount; i++) drop(ProgramArgs[i]);
    mem_free(ProgramArgs);
    ProgramArgs = NULL;
  }
  TlsFree(TlsSlot);
  TlsSlot = 0;
  DeleteCriticalSection(&Lock);
  DeleteCriticalSection(&OutLock);
}

void xr_catch_crashes(void) { SetUnhandledExceptionFilter(crashed); }

// The start of an executable
void xr_start(void) {
  xr_catch_crashes();
  ExitProcess(xr_run());
}
