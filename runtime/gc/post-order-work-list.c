#include "post-order-work-list.h"

#if (defined (MLTON_GC_INTERNAL_FUNCS))

/* This file shares no code with cc-work-list.c. The chunk handling follows
 * CC_workList_push and CC_workList_pop, and the field traversal follows
 * advanceOneField, in the same order, but from the layout recorded in the
 * element instead of the object's header, so that objects may move while on
 * the work list. Stack frames are walked with findStackNonEmptyFrameTop
 * (stack.c), as CC_workList does. */


void PO_workList_init(
  GC_state s,
  PO_workList w,
  size_t metaSize)
{
  w->metaSize = metaSize;
  /* Keep every element (and so its metadata, which starts right after the
   * struct PO_workList_elem) aligned to 8 bytes. */
  w->elemSize = align(sizeof(struct PO_workList_elem) + metaSize, 8);

  HM_chunkList c = &(w->storage);
  HM_initChunkList(c);
  /* Every chunk must fit at least one element: see PO_workList_reserveElem,
   * which moves to the next chunk without checking its size. */
  w->currentChunk = HM_allocateChunkWithPurpose(
    s,
    c,
    w->elemSize,
    BLOCK_FOR_GC_WORKLIST);
}


void PO_workList_free(GC_state s, PO_workList w) {
  HM_freeChunksInListWithInfo(s, &(w->storage), NULL, BLOCK_FOR_GC_WORKLIST);
  w->currentChunk = NULL;
}


/* Empty when currentChunk is the first chunk and it is empty. (By the
 * invariants on struct PO_workList, the chunk after it, if any, is then
 * empty too.) */
bool PO_workList_isEmpty(
  __attribute__((unused)) GC_state s,
  PO_workList w)
{
  HM_chunk curr = w->currentChunk;
  assert(NULL != curr);
  assert(NULL == curr->nextChunk
         || HM_getChunkFrontier(curr->nextChunk)
            == HM_getChunkStart(curr->nextChunk));
  return
    (w->storage.firstChunk == curr)
    && (HM_getChunkFrontier(curr) == HM_getChunkStart(curr));
}


static inline void* PO_workList_elemMeta(PO_workList_elem elem) {
  return (void*)((pointer)elem + sizeof(struct PO_workList_elem));
}


/* Reserves space for one more element on top of the work list and returns
 * its address. */
static PO_workList_elem PO_workList_reserveElem(
  GC_state s,
  PO_workList w)
{
  HM_chunkList list = &(w->storage);
  HM_chunk chunk = w->currentChunk;
  size_t elemSize = w->elemSize;

  if (HM_getChunkSizePastFrontier(chunk) < elemSize) {
    if (chunk->nextChunk != NULL) {
      chunk = chunk->nextChunk; // this will be an empty chunk
    } else {
      chunk = HM_allocateChunkWithPurpose(
        s,
        list,
        elemSize,
        BLOCK_FOR_GC_WORKLIST);
    }
    w->currentChunk = chunk;
  }

  assert(NULL != chunk);
  assert(HM_getChunkSizePastFrontier(chunk) >= elemSize);
  assert(chunk == w->currentChunk);

  pointer frontier = HM_getChunkFrontier(chunk);
  HM_updateChunkFrontierInList(
    list,
    chunk,
    frontier + elemSize);

  return (PO_workList_elem)frontier;
}


void* PO_workList_push(
  GC_state s,
  PO_workList w,
  objptr op)
{
  pointer p = objptrToPointer(op, NULL);

  /* The only read of op's header. op may already have been forwarded, and
   * may be forwarded at any time: getRacyHeader follows the forwarding
   * pointers to a valid header. A copy has the same type and length, so
   * the layout holds for op's own copy, whose fields are what we read. */
  GC_header header = getRacyHeader(p);
  GC_objectTypeTag tag;
  uint16_t bytesNonObjptrs, numObjptrs;
  splitHeader(s, header, &tag, NULL, &bytesNonObjptrs, &numObjptrs);

  struct PO_workList_elem elem;
  elem.op = op;
  elem.tag = (uint8_t)tag;
  elem.bytesNonObjptrs = bytesNonObjptrs;
  elem.numObjptrs = numObjptrs;
  elem.objptrIdx = 0;

  if (NORMAL_TAG == tag) {
    elem.done = (0 == numObjptrs);
  }
  else if (SEQUENCE_TAG == tag) {
    elem.u.sequence.numCells = getSequenceLength(p);
    elem.u.sequence.cellIdx = 0;
    elem.done = (0 == numObjptrs) || (0 == elem.u.sequence.numCells);
  }
  else if (STACK_TAG == tag) {
    GC_stack stack = (GC_stack)p;
    assert(stack->used <= stack->reserved);
    pointer bottom = getStackBottom(s, stack);
    pointer frameTop =
      findStackNonEmptyFrameTop(s, bottom, getStackTop(s, stack));
    elem.u.stack.bottom = bottom;
    elem.u.stack.frameTop = frameTop;
    elem.done = (NULL == frameTop);
  }
  else {
    DIE("PO_workList_push: cannot handle tag %u", tag);
  }

  PO_workList_elem slot = PO_workList_reserveElem(s, w);
  *slot = elem;

  void* meta = PO_workList_elemMeta(slot);
  assert(isAligned((size_t)meta, 8));
  return meta;
}


/* Makes w->currentChunk hold the top element, moving back a chunk if the
 * current one is empty. Returns the chunk, or NULL if the whole work list
 * is empty. */
static HM_chunk PO_workList_topChunk(
  GC_state s,
  PO_workList w)
{
  HM_chunkList list = &(w->storage);
  HM_chunk chunk = w->currentChunk;

  if (HM_getChunkFrontier(chunk) <= HM_getChunkStart(chunk)) {
    // chunk is empty; try to move backwards

    HM_chunk prevChunk = chunk->prevChunk;
    if (prevChunk == NULL) {
      // whole work list is empty
      return NULL;
    }

    /** Otherwise, there is a chunk before us. It's now safe (for cost
      * amortization) to delete the chunk after us, if there is one.
      */
    if (NULL != chunk->nextChunk) {
      HM_chunk nextChunk = chunk->nextChunk;
      HM_unlinkChunk(list, nextChunk);
      HM_freeChunkWithInfo(s, nextChunk, NULL, BLOCK_FOR_GC_WORKLIST);
    }

    assert(NULL == chunk->nextChunk);
    assert(prevChunk == chunk->prevChunk);

    chunk = prevChunk;
    w->currentChunk = chunk;
  }

  assert(w->currentChunk == chunk);
  assert(HM_getChunkFrontier(chunk) >= HM_getChunkStart(chunk) + w->elemSize);
  return chunk;
}


/* Returns the next field of elem, which must not be done, and moves past
 * it, setting elem->done after the last one. Reads only the element and the
 * object's fields (and a stack's frames), never the object's header. Same
 * order as advanceOneField. */
static objptr* PO_workList_nextField(GC_state s, PO_workList_elem elem) {
  pointer p = objptrToPointer(elem->op, NULL);
  uint16_t idx = elem->objptrIdx;

  assert(!elem->done);

  if (NORMAL_TAG == elem->tag) {
    assert(idx < elem->numObjptrs);
    objptr *field =
      (objptr*)(p + elem->bytesNonObjptrs + (idx * OBJPTR_SIZE));
    elem->objptrIdx++;
    elem->done = (elem->objptrIdx == elem->numObjptrs);
    return field;
  }

  if (SEQUENCE_TAG == elem->tag) {
    size_t bytesPerCell =
      elem->bytesNonObjptrs + (elem->numObjptrs * OBJPTR_SIZE);
    GC_sequenceLength cellIdx = elem->u.sequence.cellIdx;
    assert(cellIdx < elem->u.sequence.numCells);
    assert(idx < elem->numObjptrs);

    objptr *field =
      (objptr*)(
        p                            // object start
        + (cellIdx * bytesPerCell)   // cell offset
        + elem->bytesNonObjptrs      // objptrs offset
        + (idx * OBJPTR_SIZE)        // current objptr offset
      );

    elem->objptrIdx++;
    if (elem->objptrIdx == elem->numObjptrs) {
      elem->objptrIdx = 0;
      elem->u.sequence.cellIdx++;
      elem->done = (elem->u.sequence.cellIdx == elem->u.sequence.numCells);
    }
    return field;
  }

  if (STACK_TAG == elem->tag) {
    pointer bottom = elem->u.stack.bottom;
    pointer top = elem->u.stack.frameTop;

    GC_frameInfo frameInfo = getFrameInfoFromFrameTopPointer(s, top);
    // index zero of this array is size
    GC_frameOffsets frameOffsets = frameInfo->offsets;
    pointer frameStart = top - frameInfo->size;

    assert(frameOffsets[0] > 0);
    assert(idx < frameOffsets[0]);
    assert(frameStart >= bottom);

    objptr *field = (objptr*)(frameStart + frameOffsets[idx+1]);
    elem->objptrIdx++;

    if (elem->objptrIdx == frameOffsets[0]) {
      /** walk backwards until we find a frame that has at least one objptr
        * or, until we find the end of the stack.
        */
      pointer newTop = findStackNonEmptyFrameTop(s, bottom, frameStart);
      elem->u.stack.frameTop = newTop;
      elem->objptrIdx = 0;
      elem->done = (NULL == newTop);
    }
    return field;
  }

  DIE("PO_workList_nextField: cannot handle tag %u", elem->tag);
  return NULL;
}


void PO_workList_pop(
  GC_state s,
  PO_workList w,
  struct PO_workList_popResult *result)
{
  HM_chunkList list = &(w->storage);
  HM_chunk chunk = PO_workList_topChunk(s, w);
  if (NULL == chunk) {
    result->kind = PO_WORKLIST_EMPTY;
    result->field = NULL;
    result->op = BOGUS_OBJPTR;
    result->meta = NULL;
    return;
  }

  pointer frontier = HM_getChunkFrontier(chunk);
  pointer elemPtr = frontier - w->elemSize;
  PO_workList_elem elem = (PO_workList_elem)elemPtr;

  result->op = elem->op;
  result->meta = PO_workList_elemMeta(elem);

  if (elem->done) {
    /* Everything pushed after this element has been finished, and it has no
     * fields left: remove it. Its memory stays in place (popping never frees
     * the current chunk) so result->meta is readable until the next push or
     * pop. */
    HM_updateChunkFrontierInList(list, chunk, elemPtr);
    result->kind = PO_WORKLIST_FINISH;
    result->field = NULL;
    return;
  }

  /* Unlike CC_workList_pop, keep the element even after its last field: it
   * is finished by a later pop, after everything pushed on top of it. */
  result->kind = PO_WORKLIST_FIELD;
  result->field = PO_workList_nextField(s, elem);
  assert(NULL != result->field);
  return;
}

#endif /* MLTON_GC_INTERNAL_FUNCS */
