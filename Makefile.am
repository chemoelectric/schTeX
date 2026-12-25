# Copyright © 2026 Barry Schwartz
#
# Permission is hereby granted, free of charge, to any person
# obtaining a copy of this software and associated documentation files
# (the "Software"), to deal in the Software without restriction,
# including without limitation the rights to use, copy, modify, merge,
# publish, distribute, sublicense, and/or sell copies of the Software,
# and to permit persons to whom the Software is furnished to do so,
# subject to the following conditions: The above copyright notice and
# this permission notice shall be included in all copies or
# substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
# EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
# MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
# NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
# BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
# ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
# CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.

.DELETE_ON_ERROR:

ACLOCAL_AMFLAGS = -I m4 --install

AUTOMAKE_OPTIONS =
AUTOMAKE_OPTIONS += -Wno-portability

@GNU@ include $(top_srcdir)/silent-rules.mk

check_PROGRAMS =
bin_PROGRAMS =
lib_LTLIBRARIES =

MOSTLYCLEANFILES =
CLEANFILES =
DISTCLEANFILES =
EXTRA_DIST =
EXTRA_PROGRAMS =
EXTRA_SCRIPTS =
BUILT_SOURCES =

SCHTEX_SRC =
SCHTEXLIB_SRC =

EXTRA_DIST += silent-rules.mk

DISTCLEANFILES += Makefile
DISTCLEANFILES += GNUmakefile

CSC_OPTIONS =

CALM1_FLAGS =
CALM1_FLAGS += --comment-style=r7rs
CALM1_FLAGS += -D'SRCDIR=$(srcdir)'
CALM1_FLAGS += -D'PACKAGE=$(PACKAGE)'
CALM1_FLAGS += -D'VERSION=$(VERSION)'
CALM1_FLAGS += -D'HAVE-ER-MACRO=(or chibi chicken gauche sagittarius)'
CALM1_FLAGS += -D'HAVE-ICON-MACRO=(or chibi chicken gauche sagittarius)'

$(abs_srcdir)/schtex-lib/%.sld: $(abs_srcdir)/schtex-lib/%.sld.calm1
	CALM1_PATH=$(abs_srcdir) $(CALM1) $(CALM1_FLAGS) $(<) -o $(@)

$(abs_srcdir)/%: $(abs_srcdir)/%.calm1
	CALM1_PATH=$(abs_srcdir) $(CALM1) $(CALM1_FLAGS) $(<) -o $(@)

.PHONY: build-chicken
build-chicken: $(SCHTEX_SRC) $(SCHTEXLIB_SRC)
	CSC_OPTIONS='$(CSC_OPTIONS)' \
	  $(CHICKEN_INSTALL) -n 2>&1 | \
	  $(SED) -e '/^Warning: indirect export of syntax binding in module/d' \
	         -e '/^[[:space:]]*$$/d'

.PHONY: maintainer-build maintainer-clean

CLEAN_EXTENSIONS = {static.o,{import.{scm,so},{link,so}}}

MOSTLYCLEANFILES += schtex.{build,install}.sh

maintainer-build:: $(abs_srcdir)/schtex.egg.in
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex.egg.in
EXTRA_DIST += schtex.egg.in.calm1
EXTRA_DIST += schtex.egg.in
DISTCLEANFILES += schtex.egg

EXTRA_DIST += schtex.scm
CLEANFILES += schtex

EXTRA_DIST += schpltotf.scm
CLEANFILES += schpltotf

EXTRA_DIST += schtex-lib/types.sld
SCHTEXLIB_SRC += schtex-lib/types.sld
CLEANFILES += schtex-lib.types.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/box.sld
SCHTEXLIB_SRC += schtex-lib/box.sld
CLEANFILES += schtex-lib.box.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/bytevector.sld
SCHTEXLIB_SRC += schtex-lib/bytevector.sld
CLEANFILES += schtex-lib.bytevector.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/assume.sld
SCHTEXLIB_SRC += schtex-lib/assume.sld
CLEANFILES += schtex-lib.assume.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/fixnum.sld
SCHTEXLIB_SRC += schtex-lib/fixnum.sld
CLEANFILES += schtex-lib.fixnum.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/random-fixnum.sld
SCHTEXLIB_SRC += schtex-lib/random-fixnum.sld
CLEANFILES += schtex-lib.random-fixnum.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/continuation-capture.sld
SCHTEXLIB_SRC += schtex-lib/continuation-capture.sld
CLEANFILES += schtex-lib.continuation-capture.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/define-record-factory.sld
SCHTEXLIB_SRC += schtex-lib/define-record-factory.sld
CLEANFILES += schtex-lib.define-record-factory.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/icon-macro.sld
SCHTEXLIB_SRC += schtex-lib/icon-macro.sld
CLEANFILES += schtex-lib.icon-macro.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/er-macro.sld
SCHTEXLIB_SRC += schtex-lib/er-macro.sld
CLEANFILES += schtex-lib.er-macro.$(CLEAN_EXTENSIONS)

EXTRA_DIST += schtex-lib/call-once.sld
SCHTEXLIB_SRC += schtex-lib/call-once.sld
CLEANFILES += schtex-lib.call-once.$(CLEAN_EXTENSIONS)

maintainer-build:: $(abs_srcdir)/schtex-lib/pltotf.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/pltotf.sld
EXTRA_DIST += schtex-lib/pltotf.sld.calm1
EXTRA_DIST += schtex-lib/pltotf.sld
SCHTEXLIB_SRC += schtex-lib/pltotf.sld
CLEANFILES += schtex-lib.pltotf.$(CLEAN_EXTENSIONS)

$(abs_srcdir)/schtex-lib/format.sld: $(abs_srcdir)/schtex-lib/strcase.scm
$(abs_srcdir)/schtex-lib/format.sld: $(abs_srcdir)/schtex-lib/format.scm
$(abs_srcdir)/schtex-lib/format.sld: $(abs_srcdir)/schtex-lib/replacements-for-slib.scm
maintainer-build:: $(abs_srcdir)/schtex-lib/format.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/format.sld
EXTRA_DIST += schtex-lib/strcase.scm
EXTRA_DIST += schtex-lib/format.scm
EXTRA_DIST += schtex-lib/replacements-for-slib.scm
EXTRA_DIST += schtex-lib/format.sld.calm1
EXTRA_DIST += schtex-lib/format.sld
SCHTEXLIB_SRC += schtex-lib/format.sld
CLEANFILES += schtex-lib.format.$(CLEAN_EXTENSIONS)
DISTCLEANFILES += schtex-lib/strcase.raw
DISTCLEANFILES += schtex-lib/format.raw

$(abs_srcdir)/schtex-lib/uc-string.sld: $(abs_srcdir)/schtex-lib/unicode0.body.scm
$(abs_srcdir)/schtex-lib/uc-string.sld: $(abs_srcdir)/schtex-lib/unicode4.body.scm
$(abs_srcdir)/schtex-lib/uc-string.sld: $(abs_srcdir)/schtex-lib/uc-string-macros.calm1
maintainer-build:: $(abs_srcdir)/schtex-lib/uc-string.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/uc-string.sld
EXTRA_DIST += schtex-lib/unicode0.body.scm
EXTRA_DIST += schtex-lib/unicode4.body.scm
EXTRA_DIST += schtex-lib/uc-string-macros.calm1
EXTRA_DIST += schtex-lib/uc-string.sld.calm1
EXTRA_DIST += schtex-lib/uc-string.sld
SCHTEXLIB_SRC += schtex-lib/uc-string.sld
CLEANFILES += schtex-lib.uc-string.$(CLEAN_EXTENSIONS)
DISTCLEANFILES += schtex-lib/unicode0.body.raw
DISTCLEANFILES += schtex-lib/unicode4.body.raw

$(abs_srcdir)/schtex-lib/iset.sld: $(abs_srcdir)/schtex-lib/217.scm
$(abs_srcdir)/schtex-lib/iset.sld: $(abs_srcdir)/schtex-lib/trie.scm
maintainer-build:: $(abs_srcdir)/schtex-lib/iset.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/iset.sld
EXTRA_DIST += schtex-lib/217.scm
EXTRA_DIST += schtex-lib/trie.scm
EXTRA_DIST += schtex-lib/iset.sld.calm1
EXTRA_DIST += schtex-lib/iset.sld
SCHTEXLIB_SRC += schtex-lib/iset.sld
CLEANFILES += schtex-lib.iset.$(CLEAN_EXTENSIONS)

$(abs_srcdir)/schtex-lib/cut.sld: $(abs_srcdir)/schtex-lib/cut.scm
maintainer-build:: $(abs_srcdir)/schtex-lib/cut.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/cut.sld
EXTRA_DIST += schtex-lib/cut.scm
EXTRA_DIST += schtex-lib/cut.sld.calm1
EXTRA_DIST += schtex-lib/cut.sld
SCHTEXLIB_SRC += schtex-lib/cut.sld
CLEANFILES += schtex-lib.cut.$(CLEAN_EXTENSIONS)

#$(abs_srcdir)/schtex-lib/eager-comprehension.sld: \
#	$(abs_srcdir)/schtex-lib/ec.scm
#maintainer-build:: $(abs_srcdir)/schtex-lib/eager-comprehension.sld
#maintainer-clean::
#	-rm -f $(abs_srcdir)/schtex-lib/eager-comprehension.sld
#EXTRA_DIST += schtex-lib/ec.scm
#EXTRA_DIST += schtex-lib/eager-comprehension.sld.calm1
#EXTRA_DIST += schtex-lib/eager-comprehension.sld
#SCHTEXLIB_SRC += schtex-lib/eager-comprehension.sld
#CLEANFILES += schtex-lib.eager-comprehension.$(CLEAN_EXTENSIONS)

$(abs_srcdir)/schtex-lib/combinators.sld: \
	$(abs_srcdir)/schtex-lib/combinators-macros.calm1
maintainer-build:: $(abs_srcdir)/schtex-lib/combinators.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/combinators.sld
EXTRA_DIST += schtex-lib/combinators-macros.calm1
EXTRA_DIST += schtex-lib/combinators.sld.calm1
EXTRA_DIST += schtex-lib/combinators.sld
SCHTEXLIB_SRC += schtex-lib/combinators.sld
CLEANFILES += schtex-lib.combinators.$(CLEAN_EXTENSIONS)

maintainer-build:: $(abs_srcdir)/schtex-lib/param.sld
maintainer-clean:: ; -rm -f $(abs_srcdir)/schtex-lib/param.sld
EXTRA_DIST += schtex-lib/param.sld.calm1
EXTRA_DIST += schtex-lib/param.sld
SCHTEXLIB_SRC += schtex-lib/param.sld
CLEANFILES += schtex-lib.param.$(CLEAN_EXTENSIONS)

config.status: schtex.egg.in.calm1
