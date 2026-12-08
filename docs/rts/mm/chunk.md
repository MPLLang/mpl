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
[Heap Objects](object.html). Every [heap](heap.html) stores its objects in a
list of chunks. Each chunk begins with its metadata, the **chunk descriptor**,
which is the type
[`HM_chunk`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L45-L90)
in `runtime/gc/chunk.h`.

Chunks are made of **blocks**, which come from the run-time system's
**block allocator**. This page describes the code as of commit `10112587c`.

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
gives the address just past the descriptor and the gap. Allocation moves the
frontier forward; the functions that update it are typically used to
[reflect bumps made by the mutator](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L291-L304).

![Layout of a chunk]({{site.baseurl}}/assets/chunk-layout.png){:width="85%"}

The start gap holds data that is not an ML object, such as a heap record,
[at the front of the chunk](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L57-L63).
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
returns all of them to the block allocator.

To give a thread more room,
[`HM_HH_extend`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap.c#L616-L669)
adds a new chunk to the thread's heap, points the chunk's `levelHead` at that
heap, and makes it the thread's current chunk.

## Chunk descriptor

As of commit `10112587c`, `struct HM_chunk` has the fields below, in this
order. None of them is declared `_Atomic`. The struct is 8-byte aligned, and a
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
* `retireChunk` (`bool`): the comment says it is
  [set during entanglement in "safe" mode](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/chunk.h#L69-L72),
  to help disable local collections for a while. When a local collection
  frees a heap's chunks, it hands a chunk with this flag set to epoch-based
  reclamation (`HM_EBR_retire`)
  [instead of freeing it](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap-collection.c#L735-L744).
* `mightContainMultipleObjects` (`bool`): true in a new chunk; false in a
  chunk that holds a single large sequence or a call-stack.
* `tmpHeap` (`void*`): used by a
  [Concurrent Garbage Collection](cgc.html) to tell whether a chunk is in its
  [from-space or to-space](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/concurrent-collection.c#L134-L140).
* `container` (`SuperBlock`) and `numBlocks` (`size_t`): where the chunk's
  blocks came from (a superblock, or `NULL` for a megablock; see below) and how
  many there are. Freeing the chunk uses both to give the blocks back.
* `decheckState` (`decheck_tid_t`): used by
  [Entanglement Detection and Management](../em). When a chunk is added to a
  thread's heap, it is set from the thread's `decheckState` if the run-time
  system is built with `DETECT_ENTANGLEMENT`, and to `DECHECK_BOGUS_TID`
  otherwise
  ([`HM_HH_extend`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/hierarchical-heap.c#L646-L650)).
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

## The block allocator

The block allocator hands out groups of contiguous blocks. Its header comment
says it is inspired by Hoard, the multithreaded allocator of Berger et al.
([`block-allocator.h`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L7-L12)).
Each processor has its own local allocator,
[`BlockAllocator`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L148-L162),
and all processors share one
[`GlobalBlockAllocator`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L165-L175)
([`GC_lateInit`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L717),
[`GC_duplicate`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L753)).

A request for some number of blocks is rounded up to a power of two,
2<sup>c</sup> blocks; c is the request's **size class**
([`computeSizeClass`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L185-L191)).
Where the blocks come from depends on c and two run-time options,
`superblock-threshold` (default 7) and `megablock-threshold` (default 18)
([`allocateBlocksWithPurpose`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L554-L606)).

### Superblocks

A request with c below `superblock-threshold` is served by the processor's
local allocator, from **superblocks**. A superblock is one block for its own
metadata,
[`SuperBlock`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L74-L110),
followed by 2<sup>`superblock-threshold`</sup> blocks (128 by default)
([`mmapNewSuperBlocks`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L260-L289)).
A superblock serves one size class at a time, in groups of 2<sup>c</sup>
blocks, from its free list or from its unused space
([`allocateInSuperBlock`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L292-L335)).
A completely empty superblock can switch to another size class.

The local allocator keeps its superblocks in lists, by size class and by
[fullness group](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L132-L140):
`COMPLETELY_FULL`, `NEARLY_FULL`, `SOMEWHAT_FULL` and `NEARLY_EMPTY`. One more
list holds the `COMPLETELY_EMPTY` superblocks of all size classes.
[`fullness`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L31-L48)
picks the group from the number of free blocks and the run-time option
`emptiness-fraction` (default 0.25). To allocate, the allocator takes the
first superblock in the `NEARLY_FULL`, `SOMEWHAT_FULL` or `NEARLY_EMPTY` list
of the size class, in that order, and then a completely empty one
([`tryAllocateAndAdjustSuperBlocks`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L360-L402)).
If there is none, it maps new superblocks: enough to cover
`alloc-blocks-min-size` bytes (1024 blocks by default), or a single superblock
if that mapping fails.

Blocks freed by the processor that owns their superblock go straight back to
the superblock's free list. Blocks of another processor's superblock are
pushed, with a compare-and-swap, onto that processor's `firstFreedByOther`
list
([`freeBlocks`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L680-L692)).
The owner moves them into its own lists the next time it serves a request
from its superblocks
([`clearOutOtherFrees`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L419-L439)).

### Megablocks

A request with c at or above `superblock-threshold` is a **megablock**, and
goes to the global allocator. A freed megablock whose size class is below
`megablock-threshold` is kept, in a list for its size class, under a mutex
([`freeMegaBlock`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L442-L472)).
A new request reuses a kept megablock of its own size class or the next one
up, if one is big enough
([`tryFindMegaBlock`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L475-L524)).
Otherwise it maps a new one. A megablock of size class `megablock-threshold`
or more is never kept: freeing it unmaps it.

As of commit `10112587c`, those large megablocks are the only memory the block
allocator returns to the operating system. Superblocks and smaller megablocks
are kept for reuse.

`mmap` only guarantees page alignment. When the block size is larger than a
page,
[`mmapBlockAligned`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L236-L257)
maps a little extra and releases the excess, so that blocks stay aligned.

### Purposes and debugging

Each request names a **purpose**,
[`BlockPurpose`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L20-L32),
such as `BLOCK_FOR_HEAP_CHUNK` or `BLOCK_FOR_REMEMBERED_SET`. The allocators
count the blocks allocated and freed for each purpose, and
[`logCurrentBlockUsage`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L741-L845)
logs those counts.

With the run-time option `debug-keep-free-blocks`, freed blocks are never
reused. Each one is stamped with a magic number and a short description of
what freed it, to help find accesses to freed memory in a debugger
([`block-allocator.h`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.h#L34-L40),
[`freeBlocks`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/block-allocator.c#L631-L656)).

## Run-time options

These options go between `@mpl` and `--` on a program's command line, as in
[Common Commands](../../common-cmds.html). They are parsed in
[`processAtMLton`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L344-L393)
(`debug-keep-free-blocks`
[earlier in the same function](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L208-L210)).
[`GC_init`](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L563-L587)
sets the defaults and
[checks the values](https://github.com/MPLLang/mpl/blob/10112587ce05b4c2d0eeee37ff002a373960927d/runtime/gc/init.c#L675-L701)
after parsing.

| Option | Default | Meaning |
|---|---|---|
| `block-size` (or `min-chunk`) | the larger of the page size and 4096 bytes | The block size. A power of two, and a multiple of the page size. |
| `alloc-blocks-min-size` | 1024 blocks | How much memory to map at once for new superblocks (rounded up to whole superblocks). A positive multiple of the block size. |
| `superblock-threshold` | 7 | Size classes below it come from superblocks, which hold 2<sup>`superblock-threshold`</sup> blocks. At least 1, and at most `megablock-threshold`. |
| `megablock-threshold` | 18 | Megablocks of this size class or more are unmapped when freed. At least 1. |
| `emptiness-fraction` | 0.25 | Sets the bounds of the fullness groups. Strictly between 0 and 0.5. |
| `debug-keep-free-blocks` | off | Never reuse freed blocks (for debugging). |
