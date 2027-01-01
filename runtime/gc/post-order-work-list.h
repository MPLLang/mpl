/* A work list for post-order, depth-first traversals of the heap.
 *
 * It does the same traversal as a CC_workList (see cc-work-list.h), in the
 * same order: a stack of objects, each popped one objptr field at a time.
 * It adds two things:
 *
 *   - Per-element metadata. Each element carries metaSize bytes of
 *     caller-owned data, fixed when the work list is made.
 *
 *   - A finish event. An element is not removed when its last field is
 *     popped. It stays until everything pushed after it has been finished,
 *     and then one more pop removes it and reports it as finished. So an
 *     object is finished only after the traversal has finished every
 *     object that was pushed while it was on the work list.
 *
 * Every pushed object is finished exactly once, including objects with no
 * objptr fields. Those are finished by the first pop after they are pushed.
 *
 * Because an element stays until it is finished, the work list can grow to
 * the depth of the traversal (e.g., one element per cell of a list), where
 * a CC_workList stays small.
 *
 * The work list doesn't remember which objects it has seen: callers that
 * traverse graphs with sharing or cycles must keep track themselves.
 *
 * Objects may move while they are on the work list. Each element records
 * its object's layout when the object is pushed, reading the header with
 * getRacyHeader (so the object may already have moved), and after that the
 * work list never reads the object's header again. A concurrent collection
 * can therefore forward an object at any time: the traversal keeps reading
 * fields from the copy that was pushed, which must stay readable until the
 * object is finished. FIELD and FINISH report the object as pushed.
 */

#ifndef POST_ORDER_WORK_LIST_H
#define POST_ORDER_WORK_LIST_H

#if (defined (MLTON_GC_INTERNAL_TYPES))

typedef struct PO_workList {
  /* The elements, a stack stored in a list of chunks. Each element is a
   * struct PO_workList_elem followed by metaSize bytes of metadata,
   * elemSize bytes in all. The top element ends at the frontier of
   * currentChunk, or, if currentChunk is empty, at the frontier of the
   * chunk before it. Every chunk before currentChunk is nonempty; at most
   * one chunk follows it, and that chunk is empty (kept for reuse). */
  struct HM_chunkList storage;
  HM_chunk currentChunk;
  size_t metaSize;
  size_t elemSize;
} * PO_workList;

/* An object on the work list: its layout, read from its header once when
 * it is pushed, and the next field to hand out. */
typedef struct PO_workList_elem {
  objptr op;                 // the object, as pushed
  uint16_t bytesNonObjptrs;  // normal and sequence: per object or cell
  uint16_t numObjptrs;       // normal and sequence: per object or cell
  uint16_t objptrIdx;        // next objptr in the object, cell or frame
  uint8_t tag;               // NORMAL_TAG, SEQUENCE_TAG or STACK_TAG
  bool done;                 // no fields left: the next pop finishes it
  union {
    struct {
      GC_sequenceLength numCells;
      GC_sequenceLength cellIdx;   // cell of the next field
    } sequence;
    struct {
      pointer frameTop;      // top of the frame of the next field
      pointer bottom;        // bottom of the stack
    } stack;
  } u;
} * PO_workList_elem;

enum PO_workList_popKind {
  PO_WORKLIST_EMPTY,   // the work list is empty
  PO_WORKLIST_FIELD,   // a field of an object that still needs to be traced
  PO_WORKLIST_FINISH,  // an object has been finished and removed
};

struct PO_workList_popResult {
  enum PO_workList_popKind kind;

  /* FIELD: the field to trace. NULL otherwise. */
  objptr *field;

  /* FIELD: the object that the field belongs to.
   * FINISH: the object that was finished.
   * BOGUS_OBJPTR if EMPTY. */
  objptr op;

  /* The metadata of op, or NULL if EMPTY.
   * FIELD: stays valid while op's element is on the work list.
   * FINISH: stays valid until the next push or pop. */
  void *meta;
};

#else

struct PO_workList;
typedef struct PO_workList * PO_workList;

#endif /* MLTON_GC_INTERNAL_TYPES */

#if (defined (MLTON_GC_INTERNAL_FUNCS))

/* Makes an empty work list whose elements each carry metaSize bytes of
 * metadata (0 is allowed). */
void PO_workList_init(GC_state s, PO_workList w, size_t metaSize);

void PO_workList_free(GC_state s, PO_workList w);

bool PO_workList_isEmpty(GC_state s, PO_workList w);

/* Pushes op, even if it has no objptr fields, and returns a pointer to its
 * metadata, which the caller should initialize. The metadata starts out
 * with unspecified contents. The pointer is aligned for any type that has
 * alignment of at most 8 bytes. op may already have been forwarded: its
 * layout is read through the forwarding pointers, and its fields from op. */
void* PO_workList_push(GC_state s, PO_workList w, objptr op);

/* Pops the next event; see struct PO_workList_popResult. The work list is
 * empty once this reports PO_WORKLIST_EMPTY. */
void PO_workList_pop(
  GC_state s,
  PO_workList w,
  struct PO_workList_popResult *result);

#endif /* MLTON_GC_INTERNAL_FUNCS */

#endif /* POST_ORDER_WORK_LIST_H */
