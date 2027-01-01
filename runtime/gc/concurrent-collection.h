/**
 * @file hierarchical-heap-collection.h
 *
 * @author Jatin Arora
 *
 * @brief
 * Definition of the concurrent collection interface
 */

#ifndef CONCURRENT_COLLECTION_H_
#define CONCURRENT_COLLECTION_H_

#include "concurrent-stack.h"
#include "hierarchical-heap.h"
#include "objptr.h"
#include "deferred-promote.h"
#include "cc-work-list.h"
// #include "logger.h"


#if (defined (MLTON_GC_INTERNAL_TYPES))

// Struct to pass around args. repList is the new chunklist.
typedef struct ConcurrentCollectArgs {
  struct CC_workList worklist;
  HM_chunkList origList;
  HM_chunkList repList;
  void* toHead;
  void* fromHead;
  size_t bytesSaved;
	size_t numObjectsMarked;
  /* Every object this collection marks, so that all of them can be unmarked
   * at the end (see CC_collectWithRoots). */
  struct HM_chunkList markedObjects;
} ConcurrentCollectArgs;


enum CCState{
  CC_UNREG,
  CC_REG,
  CC_COLLECTING,
  CC_DONE
};

typedef struct ConcurrentPackage {
//  It is possible that the collection turned off and the stack isn't empty
//  This is a result of the non-atomicity in the write barrier implementation
//  from checking of isCollecting to addition into the stack
  CC_stack* rootList;
  //children roots
  objptr snapLeft;
  objptr snapRight;
  objptr snapTemp;
  // bool isCollecting;
  bool shouldCollect;
  /** Set when the heap is registered, and read by the filter of its
    * remembered set (CC_tryUnpinOrKeepPinned). */
  uint32_t depthAtRegistration;
  enum CCState ccstate;
  objptr stack;
  objptr additionalStack;

  /** For deciding when to collect. Could be cleaned up.
    */
  size_t bytesAllocatedSinceLastCollection;
  size_t bytesSurvivedLastCollection;

  /** To avoid races with other processor adding to the remset (writebarrier or
    * promotions).
    */
  // struct HM_chunkList remSet;

} * ConcurrentPackage;

#else

struct ConcurrentPackage;
typedef struct ConcurrentPackage *ConcurrentPackage;

#endif


#if (defined (MLTON_GC_INTERNAL_BASIS))

PRIVATE void GC_updateObjectHeader(GC_state s, pointer p, GC_header newHeader);

#endif



#if (defined (MLTON_GC_INTERNAL_FUNCS))

// Assume complete access in this function
// This function constructs a HM_chunkList of reachable chunks without copying them
// Then it adds the remaining chunks to the free list.
// The collections here proceeds here at the chunk level of granularity. i.e if one obj
// in the chunk is live then the whole chunk is. However, tracing is at the granularity of objects.
// Objects in chunks that are preserved may point to chunks that are not. But such objects aren't
// reachable.
void CC_collectWithRoots(
	GC_state s,
	struct HM_HierarchicalHeap * targetHH,
	GC_thread thread,
	size_t *bytesSaved,
	size_t *numObjectsMarked);
	
void CC_collectAtPublicLevel(GC_state s, GC_thread thread, uint32_t depth);
void CC_addToStack(GC_state s, ConcurrentPackage cp, pointer p);
void CC_initStack(GC_state s, ConcurrentPackage cp);


bool CC_isPointerMarked (pointer p);
void printObjPtrFunction(GC_state s, objptr* opp, void* rawArgs);
void CC_clearMutationStack(ConcurrentPackage cp);
#endif

#endif
