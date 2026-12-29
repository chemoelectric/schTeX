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

AC_PREREQ([2.72])

AC_INIT([schtex],[1.0.0])

AC_CONFIG_SRCDIR([schtex.scm])

AC_CONFIG_MACRO_DIR([m4])
AC_CONFIG_AUX_DIR([build-aux])
AC_CANONICAL_BUILD                 dnl On what platform are we compiling?
AC_CANONICAL_HOST                  dnl For what platform are we compiling?
AC_USE_SYSTEM_EXTENSIONS           dnl Define such macros as _GNU_SOURCE.

AM_INIT_AUTOMAKE([foreign tar-pax no-dist-gzip dist-xz])
AM_SILENT_RULES([yes])
AM_MAINTAINER_MODE

AC_ARG_ENABLE([color],
  [AS_HELP_STRING([--disable-color],
    [disable color in test outputs])],
  [enable_color="${enableval}"],
  [enable_color=yes])
AC_SUBST([enable_color])

AC_PROG_INSTALL
AC_PROG_LN_S
AC_PROG_MAKE_SET
AC_PROG_MKDIR_P
AC_PROG_AWK
AC_PROG_SED
AC_PROG_GREP
AC_PROG_FGREP
AC_PROG_EGREP
AC_CHECK_PROGS([CALM1],[calm1])
AC_CHECK_PROGS([CHIBI_SCHEME],[chibi-scheme])
AC_CHECK_PROGS([GOSH],[gosh])
AC_CHECK_PROGS([GAUCHE_CONFIG],[gauche-config])
AC_CHECK_PROGS([SAGITTARIUS],[sagittarius])

# FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
# FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
# FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
#AM_CONDITIONAL([HAVE_CHIBI_SCHEME],[test x"$CHIBI_SCHEME" != x])
#AM_CONDITIONAL([HAVE_GOSH],[test x"$GOSH" != x])
#AM_CONDITIONAL([HAVE_GAUCHE_CONFIG],[test x"$GAUCH_CONFIG" != x])
#AM_CONDITIONAL([HAVE_SAGITTARIUS],[test x"$SAGITTARIUS" != x])
# FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
# FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
# FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME

# You can use ‘@GNU@’ to make GNU Make constructs unbothersome to
# Automake. (Often you can use ‘$(eval ...)’ instead, but @GNU@ is
# more straightforward.)
AC_SUBST([GNU],[])

CHEM_REQUIRE_GNU_MAKE_IN_PATH
CHEM_CONFIG_MAKEFILES
AC_CONFIG_LINKS([schtex-lib/unicode0.body.raw:schtex-lib/unicode0.body.scm
                 schtex-lib/unicode4.body.raw:schtex-lib/unicode4.body.scm
                 schtex-lib/strcase.raw:schtex-lib/strcase.scm
                 schtex-lib/format.raw:schtex-lib/format.scm
                 schtex-lib/logical.raw:schtex-lib/logical.scm
                 schtex-lib/ec.raw:schtex-lib/ec.scm])
AC_CONFIG_FILES([xschtex],[chmod +x xschtex])
AC_CONFIG_FILES([xschpltotf],[chmod +x xschpltotf])
AC_CONFIG_FILES([atconfig])

AC_OUTPUT

# local variables:
# coding: utf-8
# end:
