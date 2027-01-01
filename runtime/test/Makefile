## Copyright (C) 2026 Kostiantyn Dementiev.
 #
 # MLton is released under a HPND-style license.
 # See the file MLton-LICENSE for details.
 ##

# Stress tests; build the runtime libraries first, then: make -C runtime/test check

CFLAGS := -std=gnu11 -O2 -g -pthread -Wall -Wextra -pedantic -I..
LIBS := -lgmp -lm

TESTS := hh-union-find-stress hh-union-find-stress-dbg \
	cc-stack-try-close cc-stack-try-close-dbg \
	post-order-work-list post-order-work-list-dbg

.PHONY: all check clean
all: $(TESTS)

check: $(TESTS)
	@for t in $(TESTS); do echo "./$$t"; ./$$t || exit 1; done

hh-union-find-stress: hh-union-find-stress.c ../libmlton.a ../libgdtoa.a
	$(CC) $(CFLAGS) -o $@ $< ../libmlton.a ../libgdtoa.a $(LIBS)

hh-union-find-stress-dbg: hh-union-find-stress.c ../libmlton-dbg.a ../libgdtoa-dbg.a
	$(CC) $(CFLAGS) -O0 -DASSERT=1 -o $@ $< \
		../libmlton-dbg.a ../libgdtoa-dbg.a $(LIBS)

cc-stack-try-close: cc-stack-try-close.c ../libmlton.a ../libgdtoa.a
	$(CC) $(CFLAGS) -o $@ $< ../libmlton.a ../libgdtoa.a $(LIBS)

cc-stack-try-close-dbg: cc-stack-try-close.c ../libmlton-dbg.a ../libgdtoa-dbg.a
	$(CC) $(CFLAGS) -O0 -DASSERT=1 -o $@ $< \
		../libmlton-dbg.a ../libgdtoa-dbg.a $(LIBS)

post-order-work-list: post-order-work-list.c ../libmlton.a ../libgdtoa.a
	$(CC) $(CFLAGS) -o $@ $< ../libmlton.a ../libgdtoa.a $(LIBS)

post-order-work-list-dbg: post-order-work-list.c ../libmlton-dbg.a ../libgdtoa-dbg.a
	$(CC) $(CFLAGS) -O0 -DASSERT=1 -o $@ $< \
		../libmlton-dbg.a ../libgdtoa-dbg.a $(LIBS)

clean:
	rm -f $(TESTS)
