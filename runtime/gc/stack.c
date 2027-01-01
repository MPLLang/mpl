/* Copyright (C) 2012,2016,2019 Matthew Fluet.
 * Copyright (C) 1999-2007 Henry Cejtin, Matthew Fluet, Suresh
 *    Jagannathan, and Stephen Weeks.
 * Copyright (C) 1997-2000 NEC Research Institute.
 *
 * MLton is released under a HPND-style license.
 * See the file MLton-LICENSE for details.
 */

void displayStack (__attribute__ ((unused)) GC_state s,
                   GC_stack stack,
                   FILE *stream) {
  fprintf(stream,
          "\t\treserved = %"PRIuMAX"\n"
          "\t\tused = %"PRIuMAX"\n",
          (uintmax_t)stack->reserved,
          (uintmax_t)stack->used);
}

bool isStackEmpty (GC_stack stack) {
  return 0 == stack->used;
}

#if ASSERT
bool isStackReservedAligned (GC_state s, size_t reserved) {
  return isAligned (GC_STACK_METADATA_SIZE + sizeof (struct GC_stack) + reserved,
                    s->alignment);
}
#endif

/* sizeofStackSlop returns the amount of "slop" space needed between
 * the top of the stack and the end of the stack space.
 */
size_t sizeofStackSlop (GC_state s) {
  return (size_t)(2 * s->maxFrameSize);
}


/* Pointer to the bottommost word in use on the stack. */
pointer getStackBottom (ARG_USED_FOR_ASSERT GC_state s, GC_stack stack) {
  pointer res;

  res = ((pointer)stack) + sizeof (struct GC_stack);
  assert (isAligned ((size_t)res, s->alignment));
  return res;
}

/* Pointer to the topmost word in use on the stack. */
pointer getStackTop (GC_state s, GC_stack stack) {
  pointer res;

  res = getStackBottom (s, stack) + stack->used;
  assert (isAligned ((size_t)res, s->alignment));
  return res;
}

/* Pointer to the end of stack. */
pointer getStackLimitPlusSlop (GC_state s, GC_stack stack) {
  pointer res;

  res = getStackBottom (s, stack) + stack->reserved;
  // assert (isAligned ((size_t)res, s->alignment));
  return res;
}

/* The maximum value which is valid for stackTop. */
pointer getStackLimit (GC_state s, GC_stack stack) {
  pointer res;

  res  = getStackLimitPlusSlop (s, stack) - sizeofStackSlop (s);
  // assert (isAligned ((size_t)res, s->alignment));
  return res;
}

GC_frameIndex getCachedStackTopFrameIndex (GC_state s) {
  GC_frameIndex res;

  res =
    getFrameIndexFromReturnAddress
    (s, *((GC_returnAddress*)(s->stackTop - GC_RETURNADDRESS_SIZE)));
  return res;
}

GC_frameIndex getStackTopFrameIndex (GC_state s, GC_stack stack) {
  GC_frameIndex res;

  res =
    getFrameIndexFromReturnAddress
    (s, *((GC_returnAddress*)(getStackTop (s, stack) - GC_RETURNADDRESS_SIZE)));
  return res;
}

GC_frameInfo getStackTopFrameInfo (GC_state s, GC_stack stack) {
  GC_frameInfo frameInfo;

  frameInfo = getFrameInfoFromFrameIndex (s, getStackTopFrameIndex (s, stack));
  return frameInfo;
}

uint16_t getStackTopFrameSize (GC_state s, GC_stack stack) {
  GC_frameInfo frameInfo;

  assert (not (isStackEmpty (stack)));
  frameInfo = getStackTopFrameInfo (s, stack);
  return frameInfo->size;
}


size_t alignStackReserved (GC_state s, size_t reserved) {
  size_t res;

  res = alignWithExtra (s, reserved, GC_STACK_METADATA_SIZE + sizeof (struct GC_stack));
  if (DEBUG_STACKS)
    fprintf (stderr, "%"PRIuMAX" = alignStackReserved (%"PRIuMAX")\n",
             (uintmax_t)res, (uintmax_t)reserved);
  assert (isStackReservedAligned (s, res));
  return res;
}

size_t sizeofStackWithMetaData(
  ARG_USED_FOR_ASSERT GC_state s,
  size_t reserved,
  size_t promoStackReserved)
{
  size_t res;

  assert(isStackReservedAligned(s, reserved));
  assert(isAligned(promoStackReserved, s->alignment));
  res = GC_STACK_METADATA_SIZE + sizeof (struct GC_stack) + reserved + promoStackReserved;
  if (DEBUG_STACKS)
    fprintf (stderr, "%"PRIuMAX" = sizeofStackWithMetaData (%"PRIuMAX")\n",
             (uintmax_t)res, (uintmax_t)reserved);
  assert (isAligned (res, s->alignment));
  return res;
}

size_t desiredPromoStackReserved(
  GC_state s,
  size_t reserved)
{
  assert(isAligned(reserved, s->alignment));

  // Every promotable frame will have at least: a return address and a data
  // pointer (for pcall data).
  size_t minPromotableFrameSize = sizeof(GC_returnAddress) + sizeof(objptr);

  size_t maxNumberOfPromotableFrames = reserved / minPromotableFrameSize;
  return align(maxNumberOfPromotableFrames * (sizeof(pointer)), s->alignment);
}

size_t sizeofStackInitialReserved (GC_state s) {
  size_t res;

  res = alignStackReserved(s, sizeofStackSlop (s));
  return res;
}

size_t sizeofStackInitialPromoStackReserved (GC_state s) {
  return desiredPromoStackReserved(s, sizeofStackInitialReserved(s));
}

size_t getPromoStackSizeInBytes(
  __attribute__ ((unused)) GC_state s,
  GC_stack stack)
{
  return (size_t)((uintptr_t)stack->promoStackTop - (uintptr_t)stack->promoStackBot);
}

size_t getPromoStackBotOffsetInBytes(
  GC_state s,
  GC_stack stack)
{
  assert(stack->promoStackBot >= getStackLimitPlusSlop(s, stack));
  return (size_t)((uintptr_t)stack->promoStackBot - (uintptr_t)getStackLimitPlusSlop(s, stack));
}

size_t sizeofStackMinimumReserved (GC_state s, GC_stack stack) {
  size_t res;

  res = alignStackReserved (s,
                            stack->used
                            + sizeofStackSlop (s)
                            - getStackTopFrameSize (s, stack));
  return res;
}

size_t sizeofStackGrowReserved (GC_state s, GC_stack stack) {
  double reservedD;
  size_t reservedGrow, reservedMin, reservedNew;
  const size_t RESERVED_MAX = (SIZE_MAX >> 2);

  assert (isStackReservedAligned (s, stack->reserved));
  reservedD = (double)(stack->reserved);
  double reservedGrowD =
    (double)s->controls->ratios.stackCurrentGrow * reservedD;
  reservedGrow =
    reservedGrowD > (double)RESERVED_MAX
    ? RESERVED_MAX
    : (size_t)reservedGrowD;
  reservedMin = sizeofStackMinimumReserved (s, stack);
  reservedNew =
    alignStackReserved
    (s, max (reservedGrow, reservedMin));
  assert (isStackReservedAligned (s, reservedNew));
  return reservedNew;
}

size_t sizeofStackShrinkReserved (GC_state s, GC_stack stack, bool current) {
  double usedD, reservedD;
  size_t reservedMax, reservedShrink, reservedMin, reservedNew;
  const size_t RESERVED_MAX = (SIZE_MAX >> 2);

  assert (isStackReservedAligned (s, stack->reserved));
  usedD = (double)(stack->used);
  reservedD = (double)(stack->reserved);
  if (current) {
    /* Shrink current stacks. */
    double reservedMaxD =
      (double)(s->controls->ratios.stackCurrentMaxReserved) * usedD;
    reservedMax =
      reservedMaxD > (double)RESERVED_MAX
      ? RESERVED_MAX
      : (size_t)reservedMaxD;
    double reservedPermitD =
      (double)(s->controls->ratios.stackCurrentPermitReserved) * usedD;
    size_t reservedPermit =
      reservedPermitD > (double)RESERVED_MAX
      ? RESERVED_MAX
      : (size_t)reservedPermitD;
    reservedShrink =
      (stack->reserved <= reservedPermit)
      ? stack->reserved
      : (size_t)((double)(s->controls->ratios.stackCurrentShrink) * reservedD);
    reservedMin = sizeofStackMinimumReserved (s, stack);
  } else {
    /* Shrink paused stacks. */
    double reservedMaxD =
      (double)(s->controls->ratios.stackMaxReserved) * usedD;
    reservedMax =
      reservedMaxD > (double)RESERVED_MAX
      ? RESERVED_MAX
      : (size_t)reservedMaxD;
    reservedShrink =
      (size_t)((double)s->controls->ratios.stackShrink * reservedD);
    reservedMin = stack->used;
  }
  reservedNew =
    alignStackReserved
    (s, max(min(reservedMax,reservedShrink),reservedMin));
  /* It's possible that reservedNew > stack->reserved for the current
   * stack if the stack invariant is violated.  In that case, we want
   * to leave the stack alone, because some other part of the gc will
   * grow the stack.  We cannot do any growing here because we may run
   * out of to space.
   */
  assert (current or reservedNew <= stack->reserved);
  reservedNew = min (stack->reserved, reservedNew);
  assert (isStackReservedAligned (s, reservedNew));
  return reservedNew;
}

void copyStack (GC_state s, GC_stack from, GC_stack to) {
  pointer fromBottom, toBottom;

  fromBottom = getStackBottom (s, from);
  toBottom = getStackBottom (s, to);
  assert (from->used <= to->reserved);
  to->used = from->used;
  if (DEBUG_STACKS)
    fprintf (stderr, "stackCopy from "FMTPTR" to "FMTPTR" of length %"PRIuMAX"\n",
             (uintptr_t)fromBottom,
             (uintptr_t)toBottom,
             (uintmax_t)from->used);
  GC_memcpy (fromBottom, toBottom, from->used);

  /* copy and adjust promo stack */
  pointer fromPromoBot = from->promoStackBot;
  pointer toPromoBot =
    getStackLimitPlusSlop(s, to) + getPromoStackBotOffsetInBytes(s, from);
  pointer toPromoTop = toPromoBot + getPromoStackSizeInBytes(s, from);

  assert(to->promoStackReserved >= desiredPromoStackReserved(s, to->reserved));
  assert(getStackLimitPlusSlop(s, to) <= toPromoBot);
  assert(toPromoBot <= toPromoTop);
  assert(toPromoTop <= getStackLimitPlusSlop(s, to) + to->promoStackReserved);

  to->promoStackBot = toPromoBot;
  to->promoStackTop = toPromoTop;

  /* For each element of the promo stack, copy it to the new promo stack.
   * Each element is a pointer to a frame of the original call stack; these
   * need to be adjusted for the new call stack (otherwise the new promo stack
   * would danglingly point into the old stack).
   */
  size_t numPromoStackEntries = getPromoStackSizeInBytes(s, from) / sizeof(pointer);
  for (size_t i = 0; i < numPromoStackEntries; i++) {
    pointer elem = *(pointer*)(fromPromoBot + i * sizeof(pointer));
    pointer newElem = toBottom + ((uintptr_t)elem - (uintptr_t)fromBottom);
    assert(toBottom <= newElem);
    assert(newElem <= toBottom + to->used);
    *(pointer*)(toPromoBot + i * sizeof(pointer)) = newElem;
  }
}

pointer findStackNonEmptyFrameTop(GC_state s, pointer bottom, pointer top) {
  assert(bottom <= top);

  while (top > bottom) {
    GC_frameInfo frameInfo = getFrameInfoFromFrameTopPointer(s, top);
    // index zero of this array is size
    GC_frameOffsets frameOffsets = frameInfo->offsets;

    if (frameOffsets[0] > 0) {
      return top;
    }

    top -= frameInfo->size;
  }

  return NULL;
}


void copyStackFrameToNewStack (
  GC_state s,
  pointer frame,
  ARG_USED_FOR_ASSERT GC_stack from,
  GC_stack to)
{
  assert(getStackBottom(s, from) < frame);
  assert(frame <= getStackTop(s, from));

  GC_frameInfo fi = getFrameInfoFromFrameTopPointer(s, frame);
  pointer frameBottom = frame - fi->size;
  GC_memcpy(frameBottom, getStackBottom(s, to), fi->size);
  to->used = fi->size;

  /* initialize empty promo stack */
  to->promoStackBot = getStackLimitPlusSlop(s, to);
  to->promoStackTop = getStackLimitPlusSlop(s, to);
}

bool frameIsPromotable(GC_state s, pointer cursor) {
  GC_frameInfo fi = getFrameInfoFromFrameTopPointer(s, cursor);
  if (fi->sporkInfo) {
    for (uintptr_t i = 0 ; i < fi->sporkInfo->nest ; i++) {
      objptr p = *((objptr*) (cursor - fi->size + fi->sporkInfo->offset + OBJPTR_SIZE * i));
      if (!isObjptr(p)) {
        return true;
      }
    }
  }
  return false;
}


pointer getPromoStackOldestPromotableFrame(
  GC_state s,
  GC_stack stack)
{
  size_t num_frames = 0;
  pointer* bot = (pointer*)stack->promoStackBot;
  while ((pointer)bot < stack->promoStackTop && !frameIsPromotable(s, *bot)) {
    bot++;
    num_frames++;
  }

  /* SAM_NOTE: This should never happen. If it does, it means something has
   * gone terribly wrong. Leaving this check in to make sure we are aware.
   */
  if (num_frames >= 2) {
    printf("WARNING: getPromoStackOldestPromotableFrame had to look at %zu frames\n", num_frames);
    assert(FALSE);
  }

  if ((pointer)bot >= stack->promoStackTop) {
    return NULL;
  }
  pointer result = *bot;

  assert(getStackBottom(s, stack) <= result);
  assert(result <= getStackTop(s, stack));
  assert(frameIsPromotable(s, result));

  return result;
}



void updatePromoStackOldestPromotableFrame(
  GC_state s,
  GC_stack stack)
{
  size_t num_frames = 0;
  pointer* bot = (pointer*)stack->promoStackBot;
  while ((pointer)bot < stack->promoStackTop && !frameIsPromotable(s, *bot)) {
    bot++;
    num_frames++;
  }

  /* SAM_NOTE: This should never happen. If it does, it means something has
   * gone terribly wrong. Leaving this check in to make sure we are aware.
   */
  if (num_frames >= 3) {
    printf("WARNING: updatePromoStackOldestPromotableFrame had to look at %zu frames\n", num_frames);
    assert(FALSE);
  }

  if ((pointer)bot >= stack->promoStackTop) {
    stack->promoStackBot = stack->promoStackTop;
    return;
  }
  stack->promoStackBot = (pointer)bot;
  return;
}


#if ASSERT
pointer findPromotableFrame (GC_state s, GC_stack stack) {

  pointer top = getStackTop(s, stack);
  pointer bottom = getStackBottom(s, stack);

  size_t thisStackSize = (size_t)(top-bottom);
  s->cumulativeStatistics->maxStackSizeForHeartbeat =
    max(s->cumulativeStatistics->maxStackSizeForHeartbeat,
        thisStackSize);

  size_t numFrames = 0;

  pointer oldestPromotableFrame = NULL;

  pointer cursor = top;
  while (cursor > bottom) {
    numFrames++;
    
    if (frameIsPromotable(s, cursor)) {
      oldestPromotableFrame = cursor;
    }

    GC_frameInfo fi = getFrameInfoFromFrameTopPointer(s, cursor);
    cursor = cursor - fi->size;
  }

  s->cumulativeStatistics->maxStackFramesWalkedForHeartbeat =
    max(s->cumulativeStatistics->maxStackFramesWalkedForHeartbeat,
        numFrames);

  return oldestPromotableFrame;
}
#endif // ASSERT


#if ASSERT
pointer findYoungestPromotableFrame (GC_state s, GC_stack stack) {

  pointer top = getStackTop(s, stack);
  pointer bottom = getStackBottom(s, stack);

  size_t thisStackSize = (size_t)(top-bottom);
  s->cumulativeStatistics->maxStackSizeForHeartbeat =
    max(s->cumulativeStatistics->maxStackSizeForHeartbeat,
        thisStackSize);

  pointer youngestPromotableFrame = NULL;

  size_t numFrames = 0;

  pointer cursor = top;
  while (cursor > bottom && youngestPromotableFrame == NULL) {
    numFrames++;

    if (frameIsPromotable(s, cursor)) {
      youngestPromotableFrame = cursor;
    }    

    GC_frameInfo fi = getFrameInfoFromFrameTopPointer(s, cursor);
    cursor = cursor - fi->size;
  }

  s->cumulativeStatistics->maxStackFramesWalkedForHeartbeat =
    max(s->cumulativeStatistics->maxStackFramesWalkedForHeartbeat,
        numFrames);

  return youngestPromotableFrame;
}
#endif // ASSERT
