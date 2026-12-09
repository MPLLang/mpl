---
layout: page
title: Chunks
parent: Memory Management
---

# Chunks
{: .no_toc }

## Table of Contents
{: .no_toc .text-delta }
1. Table of Contents
{:toc}

A **chunk** is a contiguous, block-aligned region of memory that holds
[Heap Objects](object.html) or other run-time data. Every [heap](heap.html) stores its objects in a
list of chunks. Each chunk begins with its metadata, the **chunk descriptor**,
which is the type
[`HM_chunk`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L45-L90)
in `runtime/gc/chunk.h`.

Chunks are made of **blocks**, which come from the run-time system's
[Block Allocator](block-allocator.html). This page describes the code as of
commit `10112587c`.

## Blocks, chunks and chunk lists

A **block** is a fixed-size, aligned piece of memory. The block size is set
once, at startup, with the run-time option `block-size` (or its other name,
`min-chunk`). The default is the larger of the system page size and 4096 bytes
([`init.c`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L577-L580)).
The block size must be a power of two and a multiple of the page size
([`init.c`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L675-L680)).

A chunk is one or more contiguous blocks, starting at a block boundary. The
comment on `HM_chunk` states the key invariant: every object in a chunk begins
within the chunk's
[first block](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L35-L37).
So the descriptor of the chunk that holds an object is found by rounding the
object's address down to a multiple of the block size. This is what
[`HM_getChunkOf`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L136-L148)
does, and it is the first step of a [Heap Query](heap-query.html). When an
allocation would cross a block boundary,
[`newObject`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/new-object.c#L26-L44)
starts a new chunk after it, so that no later object begins past the first
block.

After the descriptor comes an optional **start gap**, then the objects. The
objects end at the chunk's **frontier**; the space from the frontier to the
chunk's **limit** (its end) is free.
[`HM_getChunkStart`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L427-L429)
gives the address just past the descriptor and the gap. The mutator allocates
by bumping its own frontier; the run-time system copies it into the chunk's
`frontier` field
([comment](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L291-L304)).
The figure shows a chunk of one block.

![Layout of a chunk]({{site.baseurl}}/assets/chunk-layout.png){:width="85%"}

Only the fixed-size allocator, which holds heap records and union-find nodes,
makes a start gap: it keeps a pointer to the allocator there, so that a freed
element can find its owner
([`fixed-size-allocator.c`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/fixed-size-allocator.c#L84-L96)).
[`HM_shiftChunkStart`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L431-L452)
makes the gap: it must fit in one byte, ends on an 8-byte boundary, and can
only grow while the chunk holds no objects.

A chunk may hold many objects, but some objects get a chunk of their own.
For example:

* a sequence of at least half a block
  ([`GC_sequenceAllocate`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/sequence-allocate.c#L178-L181),
  [`allocateLargeSequence`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/sequence-allocate.c#L100-L109));
* the call-stack of a thread made by
  [`newThreadWithHeap`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/new-object.c#L174-L185);
* a call-stack that grows, in
  [`growStackCurrent`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/garbage-collection.c#L85-L96).

Such a chunk has its `mightContainMultipleObjects` field set to false.

### Chunk lists

Chunks are linked into doubly linked **chunk lists** through the descriptor's
`nextChunk` and `prevChunk` fields. A list is an
[`HM_chunkList`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L93-L106),
with these fields, in order:

* `firstChunk` and `lastChunk` (`HM_chunk`): the two ends of the list.
* `usedSize` (`size_t`): the bytes in use in the list's chunks, from each
  chunk's start to its frontier.
* `size` (`size_t`): the total size of the list's chunks.

A comment notes that some chunk lists keep these two sizes up to date and
[others do not](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L628-L632).

Each heap,
[`HM_HierarchicalHeap`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap.h#L53-L81),
keeps its objects in the chunk list `chunkList`. Other run-time data is
stored in chunk lists too; for example, a heap's entanglement suspects are in
its `entanglementSuspects` list.
[`HM_appendChunkList`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L560-L594)
joins one list onto the end of another by relinking the ends.

### Getting and freeing a chunk

[`HM_allocateChunk`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L240-L266)
takes a size in bytes and appends a new chunk with at least that much free
space to a list. It adds the size of the descriptor, rounds up to whole
blocks, gets the blocks from the block allocator, and sets up the descriptor
([`HM_getFreeChunkWithPurpose`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L123-L135),
[`HM_initializeChunk`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L90-L120)).
The block allocator may hand out more blocks than requested. The chunk's
`limit` still follows the rounded request, and its `numBlocks` field records
how many blocks the chunk owns.
[`HM_freeChunk`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L180-L219)
returns all of them to the [Block Allocator](block-allocator.html).

To give a thread more room,
[`HM_HH_extend`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap.c#L616-L669)
adds a new chunk to the thread's heap at its current depth (making that heap
if needed), sets the chunk's `levelHead` to the heap's union-find node, and
makes it the thread's current chunk.

## Chunk descriptor

`struct HM_chunk` has the fields below, in this order. The struct is 8-byte
aligned, and a
compile-time assertion checks that its size is
[a multiple of 8](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L108-L109).

* `levelHead` (`struct HM_UnionFindNode *`): the union-find node that leads
  to the heap holding the chunk.
  [`HM_getLevelHead`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L509-L519)
  follows it to the heap (see [Heap Queries](heap-query.html)). It is `NULL` in
  a new chunk, and
  [`HM_unlinkChunk`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.c#L276-L315)
  clears it when it removes the chunk from a list.
* `frontier` (`pointer`): the end of the allocated objects.
* `limit` (`pointer`): the end of the chunk.
* `nextChunk` and `prevChunk` (`HM_chunk`): the neighbors in the chunk list.
* `startGap` (`uint8_t`): the size of the start gap, in bytes.
* `pinnedDuringCollection` (`bool`): used only during a
  [Local Garbage Collection](lgc.html), to mark which chunks hold pinned
  objects. It is always false
  [outside a collection](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L65-L67).
* `retireChunk` (`bool`): set when a local collection moves an object out of
  the chunk while it processes remembered-set entries
  ([`hierarchical-heap-collection.c`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap-collection.c#L1296-L1302)),
  and on the last chunk of a concurrent list when another list is appended
  ([`concurrent-list.c`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/concurrent-list.c#L210-L214)).
  When a local collection frees a heap's chunks, it hands a chunk with this
  flag set to epoch-based reclamation (`HM_EBR_retire`)
  [instead of freeing it](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap-collection.c#L735-L744).
* `mightContainMultipleObjects` (`bool`): true in a new chunk; false in a
  chunk that holds a single large sequence or a call-stack.
* `tmpHeap` (`void*`): used by a
  [Concurrent Garbage Collection](cgc.html) to tell whether a chunk is in its
  [from-space or to-space](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/concurrent-collection.c#L134-L140).
* `container` (`SuperBlock`) and `numBlocks` (`size_t`): where the chunk's
  blocks came from (a superblock, or `NULL` for a megablock; see below) and how
  many there are. Freeing the chunk uses both to give the blocks back.
* `decheckState` (`decheck_tid_t`): the id of the task that allocated in the
  chunk. [Entanglement Detection and Management](../em) compares it with the
  reading task's id
  ([`manage_entangled`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/decheck.c#L463-L470)).
  It is `DECHECK_BOGUS_TID` when the program is compiled with
  `-detect-entanglement false`.
* `magic` (`uint32_t`): set to
  [`CHUNK_MAGIC`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L25)
  (`0xcafeface`) and checked by assertions. Freeing a chunk overwrites it with
  `0xfacefade`.
* `numSuspects` (`uint32_t`): the number of entanglement-suspect entries
  that point into the chunk. A concurrent collection keeps the chunk while it
  is nonzero
  ([comment](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L85-L88),
  [`concurrent-collection.c`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/concurrent-collection.c#L1027-L1033)).
  It is not declared `_Atomic`, but the comment says it is accessed only
  atomically, and the counting functions use atomic built-ins
  ([`ES_countSuspect`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/entanglement-suspects.h#L16-L26)).
