TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

# Two opposed Unique seeds, same idiom as determ003/determ005/.../determ022:
# force a different Unique assignment order between the two compiles so a
# comparator that (still) sorts by Ord Name / Unique would produce a
# different mi_warns order and therefore a different .hi, while a
# stableNameCmp-sorted comparator produces byte-identical .hi files.
determ025:
	$(RM) A.hi A.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -dinitial-unique=0 -dunique-increment=1 A.hs
	$(CP) A.hi A.normal.hi
	$(RM) A.hi A.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -dinitial-unique=16777215 -dunique-increment=-1 A.hs
	diff A.hi A.normal.hi
