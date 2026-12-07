/* Copyright (C) 2012,2022 Matthew Fluet.
 * Copyright (C) 1999-2006 Henry Cejtin, Matthew Fluet, Suresh
 *    Jagannathan, and Stephen Weeks.
 * Copyright (C) 1997-2000 NEC Research Institute.
 *
 * MLton is released under a HPND-style license.
 * See the file MLton-LICENSE for details.
 */

/* getSequenceLengthp (p)
 *
 * Returns a pointer to the length for the sequence pointed to by p.
 */
GC_sequenceLength* getSequenceLengthp (pointer a) {
  return (GC_sequenceLength*)(a
                              - GC_HEADER_SIZE
                              - GC_SEQUENCE_LENGTH_SIZE);
}

/* getSequenceLength (p)
 *
 * Returns the length for the sequence pointed to by p.
 */
GC_sequenceLength getSequenceLength (pointer a) {
  return *(getSequenceLengthp (a));
}

uintmax_t GC_getSequenceLength (pointer a) {
  return ((uintmax_t)(getSequenceLength (a)));
}

/* getSequenceCounterp (p)
 *
 * Returns a pointer to the counter for the sequence pointed to by p.
 */
GC_sequenceCounter* getSequenceCounterp (pointer a) {
  return (GC_sequenceCounter*)(a
                               - GC_HEADER_SIZE
                               - GC_SEQUENCE_LENGTH_SIZE
                               - GC_SEQUENCE_COUNTER_SIZE);
}

/* getSequenceCounter (p)
 *
 * Returns the counter for the sequence pointed to by p.
 */
GC_sequenceCounter getSequenceCounter (pointer a) {
  return *(getSequenceCounterp (a));
}


#if ASSERT
pointer indexSequenceAtObjptrIndex (GC_state s, pointer a,
                                    GC_sequenceCounter sequenceIndex,
                                    uint32_t objptrIndex) {
  GC_header header;
  uint16_t bytesNonObjptrs;
  uint16_t numObjptrs;
  GC_objectTypeTag tag;

  header = getHeader (a);
  splitHeader(s, header, &tag, NULL, &bytesNonObjptrs, &numObjptrs);
  assert (tag == SEQUENCE_TAG);

  return a
    + (sequenceIndex * (bytesNonObjptrs + (numObjptrs * OBJPTR_SIZE)))
    + bytesNonObjptrs
    + (objptrIndex * OBJPTR_SIZE);
}
#endif


/* GC_sequenceCopy (ad, ds, as, ss, l)
 *
 * Copy l elements of as starting at ss to ad starting at ds.
 *
 * Elements with no pointers are copied with one memmove. Elements with
 * pointers are copied one at a time, each pointer through the read barrier
 * (when the source is a suspect, as the compiled read's fast path checks) and
 * the write barrier, as Array.sub and Array.update do: a memmove would store
 * pointers into ad with no write barrier, so a down-pointer would be neither
 * pinned nor remembered, and the local collections of the task that owns its
 * target could move or free what ad then points to. (MLton marks the card map
 * here for the same reason.) The compiler declares the barriers'
 * calls with modifiesFrontier, so its declaration of this call
 * (CFunction.gcSequenceCopy) says so too.
 */
void GC_sequenceCopy (GC_state s, pointer ad, size_t ds, pointer as, size_t ss, size_t l) {
  GC_header header;
  uint16_t bytesNonObjptrs;
  uint16_t numObjptrs;
  GC_objectTypeTag tag;
  size_t eltSize;

  header = getHeader (ad);
  splitHeader(s, header, &tag, NULL, &bytesNonObjptrs, &numObjptrs);
  assert (tag == SEQUENCE_TAG);

  eltSize = bytesNonObjptrs + (numObjptrs * OBJPTR_SIZE);
  if (numObjptrs == 0 or l == 0) {
    GC_memmove (as + eltSize * ss, ad + eltSize * ds, eltSize * l);
    return;
  }

  objptr dst = pointerToObjptr (ad, NULL);
  objptr src = pointerToObjptr (as, NULL);
  /* When the ranges overlap with the destination after the source, copy from
   * the last element down, as memmove would. Elements never overlap partly:
   * both ranges are whole elements of the same size. */
  bool backward = (ad == as) and (ds > ss);
  for (size_t k = 0; k < l; k++) {
    size_t i = backward ? l - 1 - k : k;
    pointer from = as + eltSize * (ss + i);
    pointer to = ad + eltSize * (ds + i);
    if (bytesNonObjptrs > 0)
      GC_memmove (from, to, bytesNonObjptrs);
    for (uint16_t j = 0; j < numObjptrs; j++) {
      objptr *fromField = (objptr*)(from + bytesNonObjptrs + j * OBJPTR_SIZE);
      objptr *toField = (objptr*)(to + bytesNonObjptrs + j * OBJPTR_SIZE);
      /* The field first, with an acquire load, then the suspect bit. A
       * writer's barrier marks src a suspect before the writer stores a new
       * pointer here, so a load that sees the pointer then sees the mark
       * (under C11's model, only if that store is a release store). Testing
       * the bit first could miss both the mark and the read barrier. */
      objptr value = __atomic_load_n (fromField, __ATOMIC_ACQUIRE);
      if (ES_contains (NULL, src))
        value = Assignable_readBarrier (s, src, fromField);
      Assignable_writeBarrier (s, dst, toField, value);
      *toField = value;
    }
  }
}
