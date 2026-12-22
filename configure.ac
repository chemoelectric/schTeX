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

# Version numbers will be increasing numbers of digits of
#
#   4π³+π²+π − 1/(24(4π³+π²+π))
#
# This is a formula for the inverse of the fine structure constant. It
# is based on a model of the electron as a toroid of immensely kinetic
# little waves within Maxwell’s electromagnetic medium.
#
# James Clerk Maxwell’s theory of electromagnetism surely is banned
# from online physics forums, so do not use this formula in one of
# those. There is supposed to be no medium. They are very strict that
# you should speak only orthodox doctrine.
#
# The author’s degree, however, was in electrical engineering, so he
# can ignore physics dogma.
#
AC_INIT([schtex],[137.0])

AC_CONFIG_SRCDIR([schtex.egg.in.calm1])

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
AC_CHECK_PROGS([CHICKEN_INSTALL],[chicken-install])
AC_CHECK_PROGS([CHICKEN_UNINSTALL],[chicken-uninstall])

# You can use ‘@GNU@’ to make GNU Make constructs unbothersome to
# Automake. (Often you can use ‘$(eval ...)’ instead, but @GNU@ is
# more straightforward.)
AC_SUBST([GNU],[])

CHEM_REQUIRE_GNU_MAKE_IN_PATH
CHEM_CONFIG_MAKEFILES
AC_CONFIG_FILES([schtex.egg])
AC_CONFIG_LINKS([schtex-lib/unicode0.body.raw:schtex-lib/unicode0.body.scm
                 schtex-lib/unicode4.body.raw:schtex-lib/unicode4.body.scm
                 schtex-lib/strcase.raw:schtex-lib/strcase.scm
                 schtex-lib/format.raw:schtex-lib/format.scm])

AC_OUTPUT

#
# A final comment.
#
# The formula above comes from the unified field theory, which was
# discovered by James Clerk Maxwell, although he could not prove his
# equations contained the law of gravitation. That has now been
# proved. Gravitation is due to stress in the electromagnetic medium
# (the field) slowing down the pace of activity. The gradient in
# speeds causes waves to curl towards a center of gravity. Matter is
# made of waves, moving mostly in toroidal arrangements, and so these
# waves, too, curl towards a center of gravity, accounting for
# gravitational mass proportional to internal kinetic energy. The
# internal kinetic energy is the inertial mass, and so the equivalence
# of gravitational and inertial masses is solved.
#
# The slowing of the pace of activity also accounts for the effect of
# gravitation on clocks, without the word magic that is “time
# dilation.” It was never possible that performing a coordinate
# transformation could have a physical effect. I do not know how to
# get this through to physicists. Your time gauge is arbitrary. There
# always had to be something like a field stress as the cause.
#
# I also do not know how to explain how perverse it was to retain
# Maxwell’s equations but pretend they did not require a medium and
# then even forget they imply and require strict action by direct
# contect.
#
# Finally, if matter be made of electromagnetic waves in the medium,
# then the Michelson-Morley experiment requires no explanation. None.
# The interferometer and the light waves simply moved together with
# the medium.
#
# That this did not occur to physicists was an enormous tragedy. It is
# an even more enormous tragedy that they will no doubt now reject the
# theory, not on scientific grounds, but on grounds that it would
# destroy all their work, lose them all their current funding sources,
# and require retracting everything in theoretical physics and
# astrophysics from the 1890s onwards.
#
# On another day we can talk about the decline of the IEEE, which is
# becoming a pseudoscientific physics organization without a strict
# engineering code of ethics. The ACM remains intact, however, despite
# that programmers no longer read “A Discipline of Programming” and
# practice almost no discipline worth practicing.
#
#      -- Frédéric Blondin Custer, 15 December 2026
# 

# local variables:
# coding: utf-8
# end:
