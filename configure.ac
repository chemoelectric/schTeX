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
# is based on a toroidal model of the electron derived from Maxwell’s
# electromagnetic theory.
#
# You will not find this model in physics textbooks. Physicists
# rejected Maxwell’s theory in the 1890s, declaring incorrectly that
# there is no electromagnetic medium. They now almost never reëvaluate
# a conclusion once they have reached it. They sometimes use Maxwell’s
# equations, but only when it suits them, and they treat the “speed of
# light” differently from how Maxwell intended. There is an
# electromagnetic medium and c is a speed unaffected by who is looking
# at it. There is a Michelson-Morley effect because the interferometer
# is itself made of waves in the medium. Thus all of theoretical
# physics developed after the rejection of the medium must be
# discarded. It is simple as that.
#
# But no, c not being the same for all “observers” does not mean you
# can make a starship. You would exceed the capacity of the medium and
# be crushed. Even if you impossibly avoided being crushed, you would
# become unstructured waves. A starship is made of structured
# electromagnetic waves, and so are you. The waves cannot exceed c
# relative to the medium.
#
# Inertial mass is proportional to the kinetic energy of those waves.
# Gravitation and gravitational “time dilation” are due to wave-speed
# gradients. This is all an intuitive mechanical picture in ordinary
# Euclidean space, once grasped.
#
# There is no “time dilation” due to motion. The Twin Paradox is a
# disproof of Special Relativity—it requires the amount of asymmetric
# aging depend on time in coasting motion, which is ridiculous. That
# is a physical effect with no cause! The usual claim the pivot causes
# the asymmetry is a brainless sophistry, because the pivot has no
# control over the quantity. This disproof of Relativity is what set
# the author looking for a different theory.
#
# Do not use this theory in physics exchanges. You will be banned.
# Expect a skeptical public who may not try to understand, for they
# defer to authority. Neil de Grasse Tyson has taught them that
# physical realities are determined by consensus amongst PhDs, not by
# things that are mechanical and can be understood without a PhD.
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

# You can use ‘@GNU@’ to make GNU Make constructs unbothersome to
# Automake. (Often you can use ‘$(eval ...)’ instead, but @GNU@ is
# more straightforward.)
AC_SUBST([GNU],[])

CHEM_REQUIRE_GNU_MAKE_IN_PATH
CHEM_CONFIG_MAKEFILES
AC_CONFIG_FILES([schtex.egg])

AC_OUTPUT

# local variables:
# coding: utf-8
# end:
