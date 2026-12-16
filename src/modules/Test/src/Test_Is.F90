! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! https://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Dennis Decker Jensen
! date: 2026-12-16
! summary: Tests that compare integers and reals
!
! This module has the generics [[is]] for integers, and [[isabs]],
! [[isrel]] and [[isnear]] for reals. `Test_More` adds strings and logical
! values to `is`. Programs should use [[Test_Method]], not this module.
!
! The bodies are in `include/Test_IsInteger.F90` and
! `include/Test_IsReal.F90`, which are included once for each kind.
!
! The module comes from fortran-testanything by Dennis Decker Jensen.
! Its licence is in `LICENSE.txt`, next to this file.
! See https://github.com/dennisdjensen/fortran-testanything

MODULE Test_Is
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
#ifdef USE_Real128
USE GlobalData, ONLY: REAL128
#endif
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Base, ONLY: WriteComparison
IMPLICIT NONE

PRIVATE

PUBLIC :: is
PUBLIC :: isabs
PUBLIC :: isrel
PUBLIC :: isnear

!----------------------------------------------------------------------------
!                                                                         is
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
! date: 2026-11-25
! summary: Tests that two integers are equal
!
! Compares `got` with `expected` and writes one test line.
! The test passes if the two integers are equal.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! The generic accepts integers of 8, 16, 32 and 64 bits.
!
! Examples
!
! - [test 1](|base|Test/examples/is_test_1.F90)
!
! See also: [[isabs]], [[isnear]]

INTERFACE is
  MODULE PROCEDURE obj_Is1, obj_Is2, obj_Is3, obj_Is4
END INTERFACE is

!----------------------------------------------------------------------------
!                                                                      isabs
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
! date: 2026-11-25
! summary: Tests two reals with an absolute tolerance
!
! Compares `got` with `expected` and writes one test line.
! The test passes if `ABS(got - expected) <= eps`.
! Equal values always pass, also if `eps` is zero.
! Equal infinities pass. An infinite value and any other value fail, and
! so does NaN.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! The generic accepts reals of 32 and 64 bits. It also accepts reals of
! 128 bits if the library has `USE_Real128`.
!
! Examples
!
! - [test 1](|base|Test/examples/isabs_test_1.F90)
! - [test 2](|base|Test/examples/isabs_test_2.F90)
! - [test 3](|base|Test/examples/isabs_test_3.F90)
!   infinities, NaN and very large values
!
! See also: [[isrel]], [[isnear]], [[is]]

INTERFACE isabs
  MODULE PROCEDURE obj_IsAbs1, obj_IsAbs2
END INTERFACE isabs

#ifdef USE_Real128
INTERFACE isabs
  MODULE PROCEDURE obj_IsAbs3
END INTERFACE isabs
#endif

!----------------------------------------------------------------------------
!                                                                      isrel
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
! date: 2026-11-25
! summary: Tests two reals with a relative tolerance
!
! Compares `got` with `expected` and writes one test line.
! The test passes if
! `ABS(got - expected) <= eps * (ABS(got) + ABS(expected))`.
! Equal values always pass, also if both are zero.
! Equal infinities pass. An infinite value and any other value fail, and
! so does NaN.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! Examples
!
! - [test 1](|base|Test/examples/isrel_test_1.F90)
! - [test 2](|base|Test/examples/isrel_test_2.F90)
! - [test 3](|base|Test/examples/isrel_test_3.F90)
!   infinities, NaN and very large values
!
! See also: [[isabs]], [[isnear]]

INTERFACE isrel
  MODULE PROCEDURE obj_IsRel1, obj_IsRel2
END INTERFACE isrel

#ifdef USE_Real128
INTERFACE isrel
  MODULE PROCEDURE obj_IsRel3
END INTERFACE isrel
#endif

!----------------------------------------------------------------------------
!                                                                     isnear
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
! date: 2026-11-25
! summary: Tests that the ratio of two reals is close to one
!
! Compares `got` with `expected` and writes one test line.
! The test passes if `ABS(got - expected) <= eps * ABS(expected)`.
! For a nonzero `expected` this is `ABS(got / expected - 1) <= eps`.
! If `expected` is zero, the test passes only if `got` is zero.
! Equal infinities pass. An infinite value and any other value fail, and
! so does NaN.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! Examples
!
! - [test 1](|base|Test/examples/isnear_test_1.F90)
! - [test 2](|base|Test/examples/isnear_test_2.F90)
! - [test 3](|base|Test/examples/isnear_test_3.F90)
!   infinities, NaN and very large values
!
! See also: [[isabs]], [[isrel]]

INTERFACE isnear
  MODULE PROCEDURE obj_IsNear1, obj_IsNear2
END INTERFACE isnear

#ifdef USE_Real128
INTERFACE isnear
  MODULE PROCEDURE obj_IsNear3
END INTERFACE isnear
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    obj_Is1
!----------------------------------------------------------------------------

#define IS_KIND INT8
#define IS_NAME obj_Is1
#include "./include/Test_IsInteger.F90"
#undef IS_KIND
#undef IS_NAME

!----------------------------------------------------------------------------
!                                                                    obj_Is2
!----------------------------------------------------------------------------

#define IS_KIND INT16
#define IS_NAME obj_Is2
#include "./include/Test_IsInteger.F90"
#undef IS_KIND
#undef IS_NAME

!----------------------------------------------------------------------------
!                                                                    obj_Is3
!----------------------------------------------------------------------------

#define IS_KIND INT32
#define IS_NAME obj_Is3
#include "./include/Test_IsInteger.F90"
#undef IS_KIND
#undef IS_NAME

!----------------------------------------------------------------------------
!                                                                    obj_Is4
!----------------------------------------------------------------------------

#define IS_KIND INT64
#define IS_NAME obj_Is4
#include "./include/Test_IsInteger.F90"
#undef IS_KIND
#undef IS_NAME

!----------------------------------------------------------------------------
!                                        obj_IsAbs1, obj_IsRel1, obj_IsNear1
!----------------------------------------------------------------------------

#define IS_KIND REAL32
#define ISABS_NAME obj_IsAbs1
#define ISREL_NAME obj_IsRel1
#define ISNEAR_NAME obj_IsNear1
#include "./include/Test_IsReal.F90"
#undef IS_KIND
#undef ISABS_NAME
#undef ISREL_NAME
#undef ISNEAR_NAME

!----------------------------------------------------------------------------
!                                        obj_IsAbs2, obj_IsRel2, obj_IsNear2
!----------------------------------------------------------------------------

#define IS_KIND REAL64
#define ISABS_NAME obj_IsAbs2
#define ISREL_NAME obj_IsRel2
#define ISNEAR_NAME obj_IsNear2
#include "./include/Test_IsReal.F90"
#undef IS_KIND
#undef ISABS_NAME
#undef ISREL_NAME
#undef ISNEAR_NAME

!----------------------------------------------------------------------------
!                                        obj_IsAbs3, obj_IsRel3, obj_IsNear3
!----------------------------------------------------------------------------

#ifdef USE_Real128
#define IS_KIND REAL128
#define ISABS_NAME obj_IsAbs3
#define ISREL_NAME obj_IsRel3
#define ISNEAR_NAME obj_IsNear3
#include "./include/Test_IsReal.F90"
#undef IS_KIND
#undef ISABS_NAME
#undef ISREL_NAME
#undef ISNEAR_NAME
#endif

END MODULE Test_Is
