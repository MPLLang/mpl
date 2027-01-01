/* Tests for the post-order work list (gc/post-order-work-list.c).
 *
 * Objects are fake: each one is a header (plus a sequence length, for
 * sequences) in a malloc'd arena, described by a test table of object types.
 * Stacks use a test table of frame layouts. The work list itself is the real
 * one, with its chunks from the real block allocator.
 *
 * For every traversal, the driver below pushes an object the first time one
 * of the fields popped from the work list points to it. Its events are
 * compared against the same traversal done by plain recursion. The work list
 * must produce exactly the recursive order: every field of an object, in
 * order, with the traversal of a newly reached child in between, then the
 * object's finish. The original CC_workList (gc/cc-work-list.c), whose field
 * order the post-order work list follows, must produce the same fields in
 * the same order, without finishes.
 *
 * For a traversal too deep to recurse over, the driver instead checks
 * invariants that together mean post-order: each object's fields come out
 * exactly once and in order, each pushed object is finished exactly once,
 * and only after all its fields and all objects pushed from its fields.
 */

#define MLTON_GC_INTERNAL_TYPES
#include "platform.h"

#include <stdarg.h>

/* The functions under test, and what's needed to set up chunk allocation. */
bool CC_workList_isEmpty(GC_state s, CC_workList w);
void CC_workList_init(GC_state s, CC_workList w);
void CC_workList_free(GC_state s, CC_workList w);
void CC_workList_push(GC_state s, CC_workList w, objptr op);
objptr* CC_workList_pop(GC_state s, CC_workList w);
void PO_workList_init(GC_state s, PO_workList w, size_t metaSize);
void PO_workList_free(GC_state s, PO_workList w);
bool PO_workList_isEmpty(GC_state s, PO_workList w);
void* PO_workList_push(GC_state s, PO_workList w, objptr op);
void PO_workList_pop(GC_state s, PO_workList w,
                     struct PO_workList_popResult *result);
void HM_configChunks(GC_state s);
GlobalBlockAllocator initGlobalBlockAllocator(GC_state s);
void initLocalBlockAllocator(GC_state s, GlobalBlockAllocator globalBall);

/* Symbols the runtime library needs; unused here. */
C_Pthread_Key_t gcstate_key;
GC_state MLton_gcState(void) { return NULL; }

static int failures = 0;

static void fail(const char *fmt, ...) {
  va_list args;
  va_start(args, fmt);
  fprintf(stderr, "FAIL: ");
  vfprintf(stderr, fmt, args);
  fprintf(stderr, "\n");
  va_end(args);
  failures++;
  if (failures > 20) {
    fprintf(stderr, "too many failures; stopping\n");
    exit(1);
  }
}

#define CHECK(cond, ...) do { if (!(cond)) fail(__VA_ARGS__); } while (0)

/* ======================== the fake heap ======================== */

enum {
  T_STACK,     // a stack; see the frame layouts below
  T_PAIR,      // normal: 8 bytes of data, then 2 objptrs (a cons cell)
  T_TRIPLE,    // normal: no data, 3 objptrs
  T_LEAF,      // normal: 8 bytes of data, no objptrs
  T_VEC,       // sequence of 1 objptr per cell
  T_VEC2,      // sequence with cells of 8 bytes of data and 2 objptrs
  T_BYTES,     // sequence with no objptrs (e.g., a string)
  NUM_TYPES
};

static struct GC_objectType objectTypes[NUM_TYPES] = {
  [T_STACK]  = { .tag = STACK_TAG,    .hasIdentity = TRUE,  .bytesNonObjptrs = 0, .numObjptrs = 0 },
  [T_PAIR]   = { .tag = NORMAL_TAG,   .hasIdentity = FALSE, .bytesNonObjptrs = 8, .numObjptrs = 2 },
  [T_TRIPLE] = { .tag = NORMAL_TAG,   .hasIdentity = FALSE, .bytesNonObjptrs = 0, .numObjptrs = 3 },
  [T_LEAF]   = { .tag = NORMAL_TAG,   .hasIdentity = FALSE, .bytesNonObjptrs = 8, .numObjptrs = 0 },
  [T_VEC]    = { .tag = SEQUENCE_TAG, .hasIdentity = FALSE, .bytesNonObjptrs = 0, .numObjptrs = 1 },
  [T_VEC2]   = { .tag = SEQUENCE_TAG, .hasIdentity = FALSE, .bytesNonObjptrs = 8, .numObjptrs = 2 },
  [T_BYTES]  = { .tag = SEQUENCE_TAG, .hasIdentity = FALSE, .bytesNonObjptrs = 1, .numObjptrs = 0 },
};

/* Frame layouts for fake stacks. A frame of size n occupies
 * [frameTop - n, frameTop), and its return address (which here is just the
 * frame index) is the last word. offsets[0] is the number of objptr slots,
 * followed by their offsets from the frame's start. */
static const uint16_t offsets0[] = { 0 };               // no objptrs
static const uint16_t offsets1[] = { 1, 0 };            // 1 objptr
static const uint16_t offsets2[] = { 2, 8, 0 };         // 2 objptrs, out of address order
enum { NUM_FRAME_KINDS = 3 };
static struct GC_frameInfo frameInfos[NUM_FRAME_KINDS] = {
  { .kind = FUNC_FRAME, .offsets = offsets0, .size = 16 },
  { .kind = FUNC_FRAME, .offsets = offsets1, .size = 16 },
  { .kind = FUNC_FRAME, .offsets = offsets2, .size = 24 },
};

static GC_frameIndex returnAddressToFrameIndex(GC_returnAddress ra) {
  return (GC_frameIndex)ra;
}

/* Every object gets a test id, stored in the word just before its metadata
 * (header, or length and header). */
typedef struct Obj {
  pointer p;      // the object (its first field)
  int type;
  size_t length;  // sequences: number of cells; stacks: number of frames
  int *frames;    // stacks: frame kinds, from bottom to top
  pointer start;  // start of its allocation (the id word)
  size_t bytes;   // size of its allocation
  GC_header header;  // its header, to undo moves
} Obj;

static Obj *objs = NULL;
static size_t numObjs = 0, capObjs = 0;

static pointer arena = NULL;
static size_t arenaUsed = 0, arenaSize = 0;

static void resetHeap(size_t bytes) {
  for (size_t i = 0; i < numObjs; i++)
    free(objs[i].frames);
  free(arena);
  arenaSize = bytes;
  arenaUsed = 0;
  arena = calloc(1, arenaSize);
  if (NULL == arena) { fprintf(stderr, "out of memory\n"); exit(2); }
  numObjs = 0;
}

static pointer arenaAlloc(size_t bytes) {
  bytes = (bytes + 7) & ~(size_t)7;
  if (arenaUsed + bytes > arenaSize) {
    fprintf(stderr, "test arena too small\n");
    exit(2);
  }
  pointer p = arena + arenaUsed;
  arenaUsed += bytes;
  return p;
}

static size_t newObj(int type, size_t length) {
  if (numObjs == capObjs) {
    capObjs = capObjs ? 2 * capObjs : 1024;
    objs = realloc(objs, capObjs * sizeof(Obj));
  }
  GC_objectType t = &objectTypes[type];
  size_t id = numObjs++;
  Obj *o = &objs[id];
  o->type = type;
  o->length = length;
  o->frames = NULL;

  size_t meta, body;
  if (STACK_TAG == t->tag) {
    meta = GC_HEADER_SIZE;
    body = sizeof(struct GC_stack);  // frames are added by newStack
  } else if (SEQUENCE_TAG == t->tag) {
    meta = GC_SEQUENCE_METADATA_SIZE;
    body = length * (t->bytesNonObjptrs + t->numObjptrs * OBJPTR_SIZE);
  } else {
    meta = GC_NORMAL_METADATA_SIZE;
    body = t->bytesNonObjptrs + t->numObjptrs * OBJPTR_SIZE;
  }

  pointer start = arenaAlloc(8 + meta + body);
  *(uint64_t*)start = id;
  o->start = start;
  o->bytes = 8 + meta + body;
  o->p = start + 8 + meta;
  o->header =
    (GC_header)(((GC_header)type << TYPE_INDEX_SHIFT) | GC_VALID_HEADER_MASK);
  *(GC_header*)(o->p - GC_HEADER_SIZE) = o->header;
  if (SEQUENCE_TAG == t->tag)
    *(GC_sequenceLength*)(o->p - GC_HEADER_SIZE - GC_SEQUENCE_LENGTH_SIZE) =
      (GC_sequenceLength)length;
  return id;
}

/* Frame kinds listed bottom to top. */
static size_t newStack(size_t numFrames, const int *kinds) {
  size_t id = newObj(T_STACK, numFrames);
  size_t used = 0;
  for (size_t i = 0; i < numFrames; i++)
    used += frameInfos[kinds[i]].size;
  arenaAlloc(used);  // directly follows the struct GC_stack
  Obj *o = &objs[id];
  o->bytes += used;
  o->frames = malloc(numFrames * sizeof(int) + 1);
  memcpy(o->frames, kinds, numFrames * sizeof(int));
  GC_stack stack = (GC_stack)o->p;
  stack->reserved = used;
  stack->used = used;
  pointer top = o->p + sizeof(struct GC_stack);
  for (size_t i = 0; i < numFrames; i++) {
    top += frameInfos[kinds[i]].size;
    *(GC_returnAddress*)(top - GC_RETURNADDRESS_SIZE) = (GC_returnAddress)kinds[i];
  }
  return id;
}

static bool isFwd(GC_header h) { return 0 == (h & GC_VALID_HEADER_MASK); }

static size_t idOf(pointer p) {
  GC_header h = *(GC_header*)(p - GC_HEADER_SIZE);
  while (isFwd(h))  // a moved object: the type is in its current copy
    h = *(GC_header*)((pointer)(uintptr_t)h - GC_HEADER_SIZE);
  int type = (int)((h & TYPE_INDEX_MASK) >> TYPE_INDEX_SHIFT);
  size_t meta = (SEQUENCE_TAG == objectTypes[type].tag)
    ? GC_SEQUENCE_METADATA_SIZE : GC_HEADER_SIZE;
  size_t id = (size_t)*(uint64_t*)(p - meta - 8);
  if (id >= numObjs || objs[id].p != p) {
    fprintf(stderr, "idOf: not a test object\n");
    exit(2);
  }
  return id;
}

static objptr opOf(size_t id) { return (objptr)(uintptr_t)objs[id].p; }

/* Moves an object as a collection would: copies its current copy elsewhere
 * in the arena and overwrites the current copy's header with a forwarding
 * pointer to the new one. The old copies keep their fields, and pointers
 * to the object (including objs[id].p) still point to the original. */
static size_t numMoves = 0;
static void moveObj(size_t id) {
  Obj *o = &objs[id];
  size_t offset = (size_t)(o->p - o->start);
  pointer cur = o->p;
  while (isFwd(*(GC_header*)(cur - GC_HEADER_SIZE)))
    cur = (pointer)(uintptr_t)*(GC_header*)(cur - GC_HEADER_SIZE);
  pointer copyStart = arenaAlloc(o->bytes);
  memcpy(copyStart, cur - offset, o->bytes);
  pointer copy = copyStart + offset;
  *(GC_header*)(cur - GC_HEADER_SIZE) = (GC_header)(uintptr_t)copy;
  numMoves++;
}

/* Undoes every move: each original gets its header back. */
static void restoreMoves(void) {
  for (size_t i = 0; i < numObjs; i++)
    *(GC_header*)(objs[i].p - GC_HEADER_SIZE) = objs[i].header;
}

/* For moves: a separate generator, so graphs don't depend on them. */
static uint64_t moveRng = 88172645463325252ULL;
static bool coin(unsigned oneIn) {
  moveRng ^= moveRng << 13;
  moveRng ^= moveRng >> 7;
  moveRng ^= moveRng << 17;
  return 0 == moveRng % oneIn;
}

/* Number of objptr fields of an object, and the address of the k-th one in
 * the order the work list hands them out. */
static size_t numFields(size_t id) {
  Obj *o = &objs[id];
  GC_objectType t = &objectTypes[o->type];
  if (STACK_TAG == t->tag) {
    size_t n = 0;
    for (size_t i = 0; i < o->length; i++)
      n += frameInfos[o->frames[i]].offsets[0];
    return n;
  }
  if (SEQUENCE_TAG == t->tag)
    return o->length * t->numObjptrs;
  return t->numObjptrs;
}

static objptr *fieldAddr(size_t id, size_t k) {
  Obj *o = &objs[id];
  GC_objectType t = &objectTypes[o->type];
  if (STACK_TAG == t->tag) {
    // frames from the top down; within a frame, in offsets order
    pointer top = o->p + sizeof(struct GC_stack) + ((GC_stack)o->p)->used;
    for (size_t i = o->length; i-- > 0; ) {
      GC_frameInfo fi = &frameInfos[o->frames[i]];
      if (k < fi->offsets[0])
        return (objptr*)(top - fi->size + fi->offsets[k + 1]);
      k -= fi->offsets[0];
      top -= fi->size;
    }
    fprintf(stderr, "fieldAddr: out of range\n");
    exit(2);
  }
  size_t cell = t->bytesNonObjptrs + t->numObjptrs * OBJPTR_SIZE;
  size_t c = k / t->numObjptrs, j = k % t->numObjptrs;
  return (objptr*)(o->p + c * cell + t->bytesNonObjptrs + j * OBJPTR_SIZE);
}

/* child == 0 leaves the field empty (object 0 is a dummy; see startGraph). */
static void setField(size_t id, size_t k, size_t child) {
  *fieldAddr(id, k) = (0 == child) ? (objptr)0 : opOf(child);
}

/* ======================== traversals ======================== */

enum { EV_FIELD, EV_FINISH };
typedef struct TEvent { int kind; size_t id; objptr *field; } TEvent;

typedef struct Trace { TEvent *ev; size_t n, cap; } Trace;

static void emit(Trace *t, int kind, size_t id, objptr *field) {
  if (t->n == t->cap) {
    t->cap = t->cap ? 2 * t->cap : 1024;
    t->ev = realloc(t->ev, t->cap * sizeof(TEvent));
  }
  t->ev[t->n++] = (TEvent){ kind, id, field };
}

static uint8_t *visited = NULL;

static void resetVisited(void) {
  free(visited);
  visited = calloc(numObjs ? numObjs : 1, 1);
}

/* Child reached through a field, or SIZE_MAX if none. Object 0 is never a
 * child: a field holding 0 is empty. */
static size_t childOf(objptr *field) {
  if (0 == *field) return SIZE_MAX;
  return idOf((pointer)(uintptr_t)*field);
}

static void recursiveVisit(Trace *t, size_t id, bool finishes) {
  size_t n = numFields(id);
  for (size_t k = 0; k < n; k++) {
    objptr *f = fieldAddr(id, k);
    emit(t, EV_FIELD, id, f);
    size_t c = childOf(f);
    if (SIZE_MAX != c && !visited[c]) {
      visited[c] = 1;
      recursiveVisit(t, c, finishes);
    }
  }
  if (finishes)
    emit(t, EV_FINISH, id, NULL);
}

static void recursiveTraversal(Trace *t, size_t root, bool finishes) {
  resetVisited();
  visited[root] = 1;
  recursiveVisit(t, root, finishes);
}

static void fillMeta(void *meta, size_t metaSize, size_t id) {
  uint8_t *b = meta;
  for (size_t i = 0; i < metaSize; i++)
    b[i] = (uint8_t)(id * 131 + i * 7 + 1);
}

static bool metaOk(void *meta, size_t metaSize, size_t id) {
  uint8_t *b = meta;
  for (size_t i = 0; i < metaSize; i++)
    if (b[i] != (uint8_t)(id * 131 + i * 7 + 1))
      return FALSE;
  return TRUE;
}

/* Per-object state for the invariant checks. */
static size_t *fieldsSeen, *childrenPushed, *childrenFinished, *parentOf;
static uint8_t *pushed, *finished;

static void resetInvariantState(void) {
  free(fieldsSeen); free(childrenPushed); free(childrenFinished);
  free(parentOf); free(pushed); free(finished);
  size_t n = numObjs ? numObjs : 1;
  fieldsSeen = calloc(n, sizeof(size_t));
  childrenPushed = calloc(n, sizeof(size_t));
  childrenFinished = calloc(n, sizeof(size_t));
  parentOf = calloc(n, sizeof(size_t));
  pushed = calloc(n, 1);
  finished = calloc(n, 1);
}

static void *pushChecked(GC_state s, PO_workList w, size_t id, size_t parent) {
  void *meta = PO_workList_push(s, w, opOf(id));
  CHECK(0 == ((uintptr_t)meta & 7), "metadata of object %zu is not 8-aligned", id);
  fillMeta(meta, w->metaSize, id);
  pushed[id] = 1;
  parentOf[id] = parent;
  if (SIZE_MAX != parent)
    childrenPushed[parent]++;
  return meta;
}

/* Post-order traversal through the work list. Records events if t != NULL.
 * Always checks the invariants. Returns the largest number of elements on the
 * work list at once. */
/* If moveOneIn > 0, objects are moved during the traversal, as a concurrent
 * collection could: at each FIELD, the field's owner (on the work list)
 * with probability 1/moveOneIn, and a child about to be pushed likewise. */
static size_t postOrderTraversal(GC_state s, PO_workList w, size_t root,
                                 Trace *t, unsigned moveOneIn) {
  resetVisited();
  resetInvariantState();
  visited[root] = 1;
  pushChecked(s, w, root, SIZE_MAX);
  size_t live = 1, maxLive = 1;

  for (;;) {
    struct PO_workList_popResult r;
    PO_workList_pop(s, w, &r);

    if (PO_WORKLIST_EMPTY == r.kind) {
      CHECK(NULL == r.field && NULL == r.meta && BOGUS_OBJPTR == r.op,
            "EMPTY result has stray contents");
      break;
    }

    size_t id = idOf((pointer)(uintptr_t)r.op);
    CHECK(pushed[id], "event for object %zu, which was never pushed", id);
    CHECK(!finished[id], "event for object %zu after its finish", id);
    CHECK(metaOk(r.meta, w->metaSize, id),
          "metadata of object %zu changed", id);

    if (PO_WORKLIST_FIELD == r.kind) {
      size_t k = fieldsSeen[id]++;
      CHECK(k < numFields(id), "object %zu gave too many fields", id);
      if (k < numFields(id))
        CHECK(r.field == fieldAddr(id, k),
              "object %zu gave field %zu out of order", id, k);
      if (t) emit(t, EV_FIELD, id, r.field);
      CHECK(!PO_workList_isEmpty(s, w),
            "PO_workList_isEmpty is TRUE while object %zu has fields left", id);
      if (moveOneIn > 0 && coin(moveOneIn))
        moveObj(id);
      size_t c = childOf(r.field);
      if (SIZE_MAX != c && !visited[c]) {
        visited[c] = 1;
        if (moveOneIn > 0 && coin(moveOneIn))
          moveObj(c);
        pushChecked(s, w, c, id);
        CHECK(!PO_workList_isEmpty(s, w), "PO_workList_isEmpty is TRUE after a push");
        live++;
        if (live > maxLive) maxLive = live;
      }
    } else {
      CHECK(PO_WORKLIST_FINISH == r.kind, "unknown result kind %d", r.kind);
      CHECK(NULL == r.field, "FINISH result has a field");
      CHECK(fieldsSeen[id] == numFields(id),
            "object %zu finished after %zu of its %zu fields",
            id, fieldsSeen[id], numFields(id));
      CHECK(childrenFinished[id] == childrenPushed[id],
            "object %zu finished before %zu of its children",
            id, childrenPushed[id] - childrenFinished[id]);
      finished[id] = 1;
      if (SIZE_MAX != parentOf[id])
        childrenFinished[parentOf[id]]++;
      live--;
      CHECK(PO_workList_isEmpty(s, w) == (0 == live),
            "PO_workList_isEmpty is %s with %zu objects unfinished",
            PO_workList_isEmpty(s, w) ? "TRUE" : "FALSE", live);
      if (t) emit(t, EV_FINISH, id, NULL);
    }
  }

  for (size_t i = 0; i < numObjs; i++)
    CHECK(pushed[i] == finished[i], "object %zu pushed but never finished", i);
  CHECK(0 == live, "work list reported EMPTY with %zu objects unfinished", live);
  CHECK(PO_workList_isEmpty(s, w), "PO_workList_isEmpty is FALSE after EMPTY");

  /* Popping an empty work list again is fine, and still empty. */
  struct PO_workList_popResult again;
  PO_workList_pop(s, w, &again);
  CHECK(PO_WORKLIST_EMPTY == again.kind, "second pop of empty work list");
  return maxLive;
}

/* The existing (pre-order) mode, with the same rule for pushing children. */
static void preOrderTraversal(GC_state s, CC_workList w, size_t root, Trace *t) {
  resetVisited();
  visited[root] = 1;
  CC_workList_push(s, w, opOf(root));
  objptr *f;
  while (NULL != (f = CC_workList_pop(s, w))) {
    size_t owner = SIZE_MAX;
    /* Find the owner by address: fields lie inside exactly one object. */
    for (size_t i = 0; i < numObjs && SIZE_MAX == owner; i++)
      for (size_t k = 0; k < numFields(i); k++)
        if (fieldAddr(i, k) == f) { owner = i; break; }
    if (t) emit(t, EV_FIELD, owner, f);
    size_t c = childOf(f);
    if (SIZE_MAX != c && !visited[c]) {
      visited[c] = 1;
      CC_workList_push(s, w, opOf(c));
    }
  }
  CHECK(CC_workList_isEmpty(s, w), "pre-order: not empty after NULL pop");
}

static bool sameTrace(Trace *a, Trace *b, const char *what) {
  if (a->n != b->n) {
    fail("%s: %zu events, expected %zu", what, a->n, b->n);
    return FALSE;
  }
  for (size_t i = 0; i < a->n; i++) {
    if (a->ev[i].kind != b->ev[i].kind || a->ev[i].id != b->ev[i].id
        || a->ev[i].field != b->ev[i].field) {
      fail("%s: event %zu differs (kind %d id %zu, expected kind %d id %zu)",
           what, i, a->ev[i].kind, a->ev[i].id, b->ev[i].kind, b->ev[i].id);
      return FALSE;
    }
  }
  return TRUE;
}

static void dropFinishes(Trace *t) {
  size_t j = 0;
  for (size_t i = 0; i < t->n; i++)
    if (EV_FIELD == t->ev[i].kind)
      t->ev[j++] = t->ev[i];
  t->n = j;
}

/* ======================== graphs ======================== */

static uint64_t rngState;
static uint64_t rnd(void) {
  rngState ^= rngState << 13;
  rngState ^= rngState >> 7;
  rngState ^= rngState << 17;
  return rngState;
}

/* Object 0 is a dummy, so that "0 = no child" never names a real object. */
static void startGraph(size_t arenaBytes) {
  resetHeap(arenaBytes);
  newObj(T_LEAF, 0);
}

/* A hand-built graph with every kind of object, including ones with no
 * objptrs, empty sequences, a shared child, and a stack whose frames
 * include some with no objptrs. Returns the root. */
static size_t buildMixedGraph(void) {
  startGraph(1 << 22);
  size_t leaf = newObj(T_LEAF, 0);
  size_t str = newObj(T_BYTES, 5);
  size_t emptyVec = newObj(T_VEC, 0);
  size_t shared = newObj(T_PAIR, 0);
  setField(shared, 0, leaf);
  setField(shared, 1, str);

  size_t v2 = newObj(T_VEC2, 3);
  setField(v2, 0, shared);
  setField(v2, 3, emptyVec);
  setField(v2, 5, shared);  // reached again: not pushed twice

  int kinds[] = { 2, 0, 1, 0, 0 };  // bottom to top
  size_t stk = newStack(5, kinds);
  setField(stk, 0, v2);      // top frame with objptrs is kinds[2]
  setField(stk, 2, leaf);

  int noPtrKinds[] = { 0, 0 };
  size_t stkEmpty = newStack(2, noPtrKinds);
  size_t stkNone = newStack(0, NULL);

  size_t root = newObj(T_TRIPLE, 0);
  setField(root, 0, stk);
  setField(root, 1, stkEmpty);
  size_t vec = newObj(T_VEC, 2);
  setField(vec, 0, stkNone);
  setField(vec, 1, root);    // a cycle back to the root
  setField(root, 2, vec);
  return root;
}

/* A random graph: mostly a tree with random types, plus some edges to
 * earlier objects (sharing and cycles). */
static size_t buildRandomGraph(uint64_t seed, size_t n) {
  rngState = seed * 2654435761u + 1;
  startGraph(n * 8192 + (1 << 22));
  size_t first = numObjs;
  for (size_t i = 0; i < n; i++) {
    switch (rnd() % 7) {
      case 0: newObj(T_PAIR, 0); break;
      case 1: newObj(T_TRIPLE, 0); break;
      case 2: newObj(T_LEAF, 0); break;
      case 3: newObj(T_VEC, rnd() % 4); break;
      case 4: newObj(T_VEC2, rnd() % 3); break;
      case 5: newObj(T_BYTES, rnd() % 9); break;
      case 6: {
        int kinds[4];
        size_t nf = rnd() % 5;
        for (size_t k = 0; k < nf; k++) kinds[k] = (int)(rnd() % NUM_FRAME_KINDS);
        newStack(nf, kinds);
        break;
      }
    }
  }
  /* Tree edges: object i's parent is a random earlier object with a free
   * field; then fill some remaining fields with random edges. */
  for (size_t i = first + 1; i < numObjs; i++) {
    for (int tries = 0; tries < 20; tries++) {
      size_t p = first + rnd() % (i - first);
      size_t nf = numFields(p);
      if (0 == nf) continue;
      size_t k = rnd() % nf;
      if (0 != *fieldAddr(p, k)) continue;
      setField(p, k, i);
      break;
    }
  }
  for (size_t i = first; i < numObjs; i++)
    for (size_t k = 0; k < numFields(i); k++)
      if (0 == *fieldAddr(i, k) && 0 == rnd() % 4)
        setField(i, k, first + rnd() % (numObjs - first));
  return first;
}

/* A list of n cons cells: hd points to a leaf, tl to the next cell. */
static size_t buildList(size_t n) {
  startGraph(n * 320 + (1 << 16));
  size_t leaf = newObj(T_LEAF, 0);
  size_t next = 0;
  for (size_t i = 0; i < n; i++) {
    size_t cell = newObj(T_PAIR, 0);
    setField(cell, 0, leaf);
    if (0 != next) setField(cell, 1, next);
    next = cell;
  }
  return next;
}

/* ======================== main ======================== */

static const size_t metaSizes[] = { 0, 1, 7, 8, 12, 24, 100, 4000 };
enum { NUM_META_SIZES = sizeof(metaSizes) / sizeof(metaSizes[0]) };

static void compareWithRecursion(GC_state s, size_t root, const char *what) {
  char name[128];

  Trace expected = {0}, expectedFields = {0};
  recursiveTraversal(&expected, root, TRUE);
  recursiveTraversal(&expectedFields, root, FALSE);

  for (size_t m = 0; m < NUM_META_SIZES; m++) {
    struct PO_workList w;
    PO_workList_init(s, &w, metaSizes[m]);
    CHECK(w.elemSize >= sizeof(struct PO_workList_elem) + metaSizes[m]
          && 0 == w.elemSize % 8, "bad elemSize %zu", w.elemSize);
    /* Twice on the same work list: it must be reusable once empty. */
    for (int round = 0; round < 2; round++) {
      Trace got = {0};
      postOrderTraversal(s, &w, root, &got, 0);
      snprintf(name, sizeof(name), "%s, post-order, metaSize %zu, round %d",
               what, metaSizes[m], round);
      sameTrace(&got, &expected, name);
      free(got.ev);
    }
    PO_workList_free(s, &w);
  }

  /* The original CC_workList, whose field order the post-order work list
   * follows. */
  struct CC_workList w;
  CC_workList_init(s, &w);
  Trace got = {0};
  preOrderTraversal(s, &w, root, &got);
  snprintf(name, sizeof(name), "%s, CC work list", what);
  sameTrace(&got, &expectedFields, name);
  CC_workList_free(s, &w);

  /* With objects moving. Some are moved before the traversal, so they are
   * already forwarded when pushed; more move during it. The work list must
   * not read a moved object's old header (a forwarding pointer), and the
   * events must be unchanged: fields are read from the copy pushed, which
   * is the original. (Last, because the CC work list can't handle moves.) */
  static const size_t movedMetaSizes[] = { 0, 24, 100 };
  for (size_t m = 0; m < 3; m++) {
    for (size_t i = 0; i < numObjs; i++)
      if (coin(3))
        moveObj(i);
    struct PO_workList w;
    PO_workList_init(s, &w, movedMetaSizes[m]);
    Trace moved = {0};
    postOrderTraversal(s, &w, root, &moved, 4);
    snprintf(name, sizeof(name), "%s, post-order with moves, metaSize %zu",
             what, movedMetaSizes[m]);
    sameTrace(&moved, &expected, name);
    free(moved.ev);
    PO_workList_free(s, &w);
    restoreMoves();
  }

  /* Dropping finishes from the post-order trace gives the pre-order one. */
  dropFinishes(&expected);
  sameTrace(&expected, &expectedFields, "post-order minus finishes");

  free(got.ev);
  free(expected.ev);
  free(expectedFields.ev);
}

int main(int argc, char **argv) {
  size_t listLength = (argc > 1) ? (size_t)atoll(argv[1]) : 200000;

  static struct GC_controls controls;
  static struct GC_state state;
  GC_state s = &state;
  memset(&controls, 0, sizeof(controls));
  memset(&state, 0, sizeof(state));
  s->controls = &controls;
  s->sysvals.pageSize = GC_pageSize();
  s->alignment = 8;
  s->numberOfProcs = 1;
  controls.blockSize = max(s->sysvals.pageSize, 4096);
  controls.allocChunkSize = controls.blockSize;
  controls.allocBlocksMinSize = 1024 * controls.blockSize;
  controls.superblockThreshold = 7;
  controls.megablockThreshold = 18;
  controls.emptinessFraction = 0.25;
  HM_configChunks(s);
  initLocalBlockAllocator(s, initGlobalBlockAllocator(s));
  s->objectTypes = objectTypes;
  s->objectTypesLength = NUM_TYPES;
  s->frameInfos = frameInfos;
  s->frameInfosLength = NUM_FRAME_KINDS;
  s->returnAddressToFrameIndex = returnAddressToFrameIndex;

  /* 1. Single objects of each kind, including ones with nothing to trace. */
  {
    startGraph(1 << 22);
    size_t roots[] = {
      newObj(T_LEAF, 0), newObj(T_BYTES, 0), newObj(T_BYTES, 3),
      newObj(T_VEC, 0), newObj(T_VEC2, 0), newObj(T_PAIR, 0),
      newObj(T_VEC, 2), newStack(0, NULL),
    };
    int noPtrs[] = { 0, 0, 0 };
    size_t stk = newStack(3, noPtrs);
    for (size_t i = 0; i < sizeof(roots) / sizeof(roots[0]); i++)
      compareWithRecursion(s, roots[i], "single object");
    compareWithRecursion(s, stk, "stack without objptrs");
  }

  /* 2. The hand-built mixed graph. */
  compareWithRecursion(s, buildMixedGraph(), "mixed graph");

  /* 3. Random graphs. */
  for (uint64_t seed = 1; seed <= 300; seed++) {
    char what[64];
    snprintf(what, sizeof(what), "random graph %llu", (unsigned long long)seed);
    compareWithRecursion(s, buildRandomGraph(seed, 1 + seed % 60), what);
  }

  /* 4. A long list, with enough metadata that the work list spans many
   * chunks. Deep, so no recursive reference: invariants only. */
  {
    size_t root = buildList(listLength);
    struct PO_workList w;
    PO_workList_init(s, &w, 100);
    size_t maxLive = postOrderTraversal(s, &w, root, NULL, 0);
    /* Every cell is on the work list at once, at the end of the list. The
     * shared leaf is pushed once, from the first cell, and finished at once. */
    size_t expectedMax = listLength < 2 ? 2 : listLength;
    CHECK(maxLive == expectedMax,
          "long list: at most %zu elements at once, expected %zu",
          maxLive, expectedMax);
    /* Again, to reuse the chunks left from the first traversal. */
    postOrderTraversal(s, &w, root, NULL, 0);
    /* And with cells moving while they are on the work list. */
    size_t movesBefore = numMoves;
    postOrderTraversal(s, &w, root, NULL, 2);
    CHECK(numMoves - movesBefore > listLength / 2,
          "long list: only %zu moves", numMoves - movesBefore);
    restoreMoves();
    PO_workList_free(s, &w);
    printf("long list of %zu cells: post-order worklist reached %zu elements\n",
           listLength, maxLive);
  }

  if (failures > 0) {
    fprintf(stderr, "%d failure(s)\n", failures);
    return 1;
  }
  printf("OK: post-order traversals match recursion and the CC work list, "
         "also with %zu object moves\n", numMoves);
  return 0;
}
