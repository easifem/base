! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
!
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 2026-12-20
! summary: Incomplete LU factorizations and preconditioned solves
!
! The code is in the submodule `Sparsekit_ILUMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_ILUMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: ILUT
PUBLIC :: ILUTP
PUBLIC :: ILUD
PUBLIC :: ILUDP
PUBLIC :: ILUK
PUBLIC :: ILU0
PUBLIC :: MILU0
PUBLIC :: ILUGMRES
PUBLIC :: LUSolve
PUBLIC :: LUTransposeSolve

! private helpers
PRIVATE :: QuickSplit

!----------------------------------------------------------------------------
!                                                             ILUT@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-05-05
! summary: Incomplete LU factorization with two dropping rules
!
! Computes an incomplete LU factorization (ILUT) of a matrix in compressed
! sparse row (CSR) format. It is a preconditioner, for example for
! [[ILUGMRES]].
!
! The routine removes small elements in two steps.
!
! 1. It removes an element of `L` if its magnitude is at most `droptol`. For
! `U`, the limit is `droptol` times the average magnitude of the row of `A`.
! 2. It keeps only the largest elements of each row of `L` and `U`. The number
! of elements depends on `lfil`.
!
! If `droptol` is 0 and `lfil` is `n`, the result is the complete
! factorization without pivoting.
!
! The factors are in modified sparse row (MSR) format. The arrays do not store
! the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system with the
! factors. A zero pivot is not an error. The routine replaces it by a small
! number, `(0.0001 + droptol)` times the average magnitude of the row of `A`.
!
! Changes:
!
!   - 1996-08: Revised by Y. Saad, who changed the meaning of `lfil`
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Keep `lfil` elements in each row of `U`, not `lfil - 1`
!   - 2026-12-19: `iwk` can be the exact size of the factors
!   - 2026-12-20: Renamed from `ilut`
!
! Formula:
!   $$ A \approx L U $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILUT_test_1.F90)
!
! See also: [[ILUTP]], [[ILUD]], [[ILUK]], [[ILU0]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE ILUT(n, a, ja, ia, lfil, droptol, alu, jlu, ju, iwk, w, &
    jw, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: lfil
    !! number of elements to keep in each row of `L` and `U`.
    !! It does not count the diagonal.
    !! It must not be negative.
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(n)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(IN) :: iwk
    !! size of `alu` and `jlu`
    REAL(DFP), INTENT(INOUT) :: w(n + 1)
    !! work array, SIZE(w) = n + 1
    INTEGER(I4B), INTENT(INOUT) :: jw(2*n)
    !! work array, SIZE(jw) = 2*n
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! -1 if a row of `L` or `U` has more than `n` elements. Check `A`.
    !! -2 if `iwk` is too small for `L`.
    !! -3 if `iwk` is too small for `U`.
    !! -4 if `lfil` is negative.
    !! -5 if `A` has a zero row.
  END SUBROUTINE ILUT
END INTERFACE

!----------------------------------------------------------------------------
!                                                            ILUTP@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1993-09-08
! summary: ILUT factorization with column pivoting
!
! Computes an incomplete LU factorization of a matrix in compressed sparse row
! (CSR) format, with column swaps. Use it if [[ILUT]] gives small pivots. The
! routine removes small elements by the same rules as [[ILUT]].
!
! The routine changes the column numbers in `ja`. The factors use the new
! numbers too. A solve with the new matrix gives the unknowns in the new
! order. The old number of unknown `j` is `iperm(j)`. This loop restores `ja`:
!
! ```fortran
! DO k = ia(1), ia(n + 1) - 1
!   ja(k) = iperm(ja(k))
! END DO
! ```
!  The factors are in modified sparse row (MSR) format. The arrays do not
! store the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system
! with the factors. A zero pivot is not an error. The routine replaces it by a
! small number, `(0.0001 + droptol)` times the average magnitude of the row of
! `A`.
!
! Changes:
!
!   - 1996-08: Revised by Y. Saad, who changed the meaning of `lfil`
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Keep `lfil` elements in each row of `U`, not `lfil - 1`
!   - 2026-12-19: `iwk` can be the exact size of the factors
!   - 2026-12-20: Renamed from `ilutp`
!
! Formula:
!   $$ A Q \approx L U $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILUTP_test_1.F90)
!
! See also: [[ILUT]], [[ILUDP]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE ILUTP(n, a, ja, ia, lfil, droptol, permtol, mbloc, alu, &
    jlu, ju, iwk, w, jw, iperm, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`.
    !! On return, it contains the new column numbers.
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: lfil
    !! number of elements to keep in each row of `L` and `U`.
    !! It does not count the diagonal.
    !! It must not be negative.
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: permtol
    !! limit for swapping two columns.
    !! In step `i`, columns `i` and `j` can change places only if
    !! `ABS(a(i, j))*permtol > ABS(a(i, i))`.
    !! With 0 there is no swap. Good values are 0.01 to 0.1.
    INTEGER(I4B), INTENT(IN) :: mbloc
    !! size of the diagonal blocks, at least 1.
    !! A swap stays inside one block.
    !! Use `n` to allow all swaps.
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(n)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(IN) :: iwk
    !! size of `alu` and `jlu`
    REAL(DFP), INTENT(INOUT) :: w(n + 1)
    !! work array, SIZE(w) = n + 1
    INTEGER(I4B), INTENT(INOUT) :: jw(2*n)
    !! work array, SIZE(jw) = 2*n
    INTEGER(I4B), INTENT(INOUT) :: iperm(2*n)
    !! column permutation, SIZE(iperm) = 2*n.
    !! Elements 1 to `n` are the old column numbers.
    !! Elements `n + 1` to `2*n` are the new column numbers.
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! -1 if a row of `L` or `U` has more than `n` elements. Check `A`.
    !! -2 if `iwk` is too small for `L`.
    !! -3 if `iwk` is too small for `U`.
    !! -4 if `lfil` is negative.
    !! -5 if `A` has a zero row.
    !! If it is not 0, the factors are not complete and `ja` is unchanged.
  END SUBROUTINE ILUTP
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ILUD@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1995-08
! summary: Incomplete LU factorization with a drop tolerance
!
! Computes an incomplete LU factorization (ILUD) of a matrix in compressed
! sparse row (CSR) format. The routine adds `alph` times the sum of the
! removed elements of a row to its diagonal element.
!
! The routine removes an element of `L` if its magnitude is at most `tol`. For
! `U`, the limit is `tol` times the magnitude of the diagonal element. It uses
! the diagonal element before the correction with `alph`.
!
! The number of elements in a row has no other limit. [[ILUT]] has one.
!
! The factors are in modified sparse row (MSR) format. The arrays do not store
! the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system with the
! factors. A zero pivot is not an error. The routine replaces it by a small
! number, `(0.0001 + tol)` times the average magnitude of the row of `A`.
!
! @note
! The original documentation gives another rule. It compares the elements with
! `tol` times the average magnitude of the row. [[ILUDP]] uses that rule.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `ilud`
!
! Formula:
!   $$ A \approx L U $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILUD_test_1.F90)
!
! See also: [[ILUDP]], [[ILUT]], [[MILU0]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE ILUD(n, a, ja, ia, alph, tol, alu, jlu, ju, iwk, w, jw, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(IN) :: alph
    !! part of the removed elements to add to the diagonal of `U`.
    !! 0 adds nothing. 1 adds their sum, as in a MILU factorization.
    REAL(DFP), INTENT(IN) :: tol
    !! drop tolerance
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(n)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(IN) :: iwk
    !! size of `alu` and `jlu`
    REAL(DFP), INTENT(INOUT) :: w(2*n)
    !! work array, SIZE(w) = 2*n
    INTEGER(I4B), INTENT(INOUT) :: jw(2*n)
    !! work array, SIZE(jw) = 2*n
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! -1 if a row of `L` or `U` has more than `n` elements. Check `A`.
    !! -2 if `iwk` is too small.
    !! -3 if `A` has a zero row.
  END SUBROUTINE ILUD
END INTERFACE

!----------------------------------------------------------------------------
!                                                            ILUDP@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1995-08
! summary: ILUD factorization with column pivoting
!
! Computes an incomplete LU factorization of a matrix in compressed sparse row
! (CSR) format, with column swaps. The routine adds `alph` times the sum of
! the removed elements of a row to its diagonal element.
!
! The routine removes an element if its magnitude is at most `droptol` times
! the average magnitude of the row of `A`. For `L`, it compares the element
! before the division by the pivot.
!
! The routine changes the column numbers in `ja`. The factors use the new
! numbers too. A solve with the new matrix gives the unknowns in the new
! order. The old number of unknown `j` is `iperm(j)`. This loop restores `ja`:
!
! ```fortran
! DO k = ia(1), ia(n + 1) - 1
!   ja(k) = iperm(ja(k))
! END DO
! ```
!  The factors are in modified sparse row (MSR) format. The arrays do not
! store the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system
! with the factors. A zero pivot is not an error. The routine replaces it by a
! small number, `(0.0001 + droptol)` times the average magnitude of the row of
! `A`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `iludp`
!
! Formula:
!   $$ A Q \approx L U $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILUDP_test_1.F90)
!
! See also: [[ILUD]], [[ILUTP]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE ILUDP(n, a, ja, ia, alph, droptol, permtol, mbloc, alu, &
    jlu, ju, iwk, w, jw, iperm, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`.
    !! On return, it contains the new column numbers.
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(IN) :: alph
    !! part of the removed elements to add to the diagonal of `U`.
    !! 0 adds nothing. 1 adds their sum, as in a MILU factorization.
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: permtol
    !! limit for swapping two columns.
    !! In step `i`, columns `i` and `j` can change places only if
    !! `ABS(a(i, j))*permtol > ABS(a(i, i))`.
    !! With 0 there is no swap. Good values are 0.01 to 0.1.
    INTEGER(I4B), INTENT(IN) :: mbloc
    !! size of the diagonal blocks, at least 1.
    !! A swap stays inside one block.
    !! Use `n` to allow all swaps.
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(n)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(IN) :: iwk
    !! size of `alu` and `jlu`
    REAL(DFP), INTENT(INOUT) :: w(2*n)
    !! work array, SIZE(w) = 2*n
    INTEGER(I4B), INTENT(INOUT) :: jw(2*n)
    !! work array, SIZE(jw) = 2*n
    INTEGER(I4B), INTENT(OUT) :: iperm(2*n)
    !! column permutation, SIZE(iperm) = 2*n.
    !! Elements 1 to `n` are the old column numbers.
    !! Elements `n + 1` to `2*n` are the new column numbers.
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! -1 if a row of `L` or `U` has more than `n` elements. Check `A`.
    !! -2 if `iwk` is too small.
    !! -3 if `A` has a zero row.
    !! If it is not 0, the factors are not complete and `ja` is unchanged.
  END SUBROUTINE ILUDP
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ILUK@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Incomplete LU factorization with a level of fill
!
! Computes the ILU(k) factorization of a matrix in compressed sparse row (CSR)
! format. Each element has a level of fill. The nonzeros of `A` have level 0.
! The routine removes an element if its level is larger than `lfil`.
!
! The factors are in modified sparse row (MSR) format. The arrays do not store
! the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system with the
! factors.
!
! The solve routines do not need `levs`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: `iwk` can be the exact size of the factors
!   - 2026-12-20: Renamed from `iluk`
!
! Formula:
!   $$ A \approx L U $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILUK_test_1.F90)
!
! See also: [[ILU0]], [[ILUT]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE ILUK(n, a, ja, ia, lfil, alu, jlu, ju, levs, iwk, w, jw, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: lfil
    !! largest level of fill to keep.
    !! It must not be negative.
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(n)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(INOUT) :: levs(*)
    !! level of fill of each element of `U`, SIZE(levs) = iwk.
    !! The routine does not set the positions of `L`.
    INTEGER(I4B), INTENT(IN) :: iwk
    !! size of `alu`, `jlu` and `levs`
    REAL(DFP), INTENT(INOUT) :: w(n)
    !! work array, SIZE(w) = n
    INTEGER(I4B), INTENT(INOUT) :: jw(3*n)
    !! work array, SIZE(jw) = 3*n
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! -1 if a row of `L` or `U` has more than `n` elements. Check `A`.
    !! -2 if `iwk` is too small for `L`.
    !! -3 if `iwk` is too small for `U`.
    !! -4 if `lfil` is negative.
    !! -5 if the routine found a zero pivot.
  END SUBROUTINE ILUK
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ILU0@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: ILU(0) factorization
!
! Computes the incomplete LU factorization without fill, ILU(0), of a matrix
! in compressed sparse row (CSR) format. The factors have the same pattern as
! `A`.
!
! The routine is for simple problems and comparisons. [[ILUT]] is more
! reliable.
!
! The factors are in modified sparse row (MSR) format. The arrays do not store
! the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system with the
! factors.
!
! In each row, the elements of `L` must come before the diagonal, and the
! elements of `U` after it. The columns of the `L` part must be in increasing
! order. The routine does not check this order, and the factors are wrong
! without it. Use [[CSRSort]] to sort the matrix.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Report a missing diagonal element in `ierr`
!   - 2026-12-20: Renamed from `ilu0`
!
! Formula:
!   $$ A \approx L U $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILU0_test_1.F90)
!
! See also: [[MILU0]], [[ILUK]], [[ILUT]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE ILU0(n, a, ja, ia, alu, jlu, ju, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(*)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(OUT) :: iw(*)
    !! work array, SIZE(iw) = n
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! Otherwise it is the row with a zero pivot, or without a diagonal
    !! element.
  END SUBROUTINE ILU0
END INTERFACE

!----------------------------------------------------------------------------
!                                                            MILU0@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Modified ILU(0) factorization
!
! Computes the modified ILU(0) factorization of a matrix in compressed sparse
! row (CSR) format. The factors have the same pattern as `A`. The routine
! subtracts the fill of each row from the diagonal of `U`. The product of the
! factors then has the same row sums as `A`.
!
! The routine is for simple problems and comparisons. [[ILUT]] is more
! reliable.
!
! The factors are in modified sparse row (MSR) format. The arrays do not store
! the diagonal of `L`, which is 1. Use [[LUSolve]] to solve a system with the
! factors.
!
! In each row, the elements of `L` must come before the diagonal, and the
! elements of `U` after it. The columns of the `L` part must be in increasing
! order. The routine does not check this order, and the factors are wrong
! without it. Use [[CSRSort]] to sort the matrix.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Report a missing diagonal element in `ierr`
!   - 2026-12-20: Renamed from `milu0`
!
! Formula:
!   $$ L U e = A e, \quad e = (1, \ldots, 1)^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MILU0_test_1.F90)
!
! See also: [[ILU0]], [[ILUK]], [[ILUT]], [[LUSolve]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE MILU0(n, a, ja, ia, alu, jlu, ju, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: alu(*)
    !! values of `L` and `U`.
    !! Elements 1 to `n` are the inverses of the diagonal of `U`.
    !! From `n + 2` on, each row of `L` is followed by the same row of `U`.
    INTEGER(I4B), INTENT(INOUT) :: jlu(*)
    !! Elements 1 to `n + 1` are the start of each row in `alu` and `jlu`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(INOUT) :: ju(*)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(OUT) :: iw(*)
    !! work array, SIZE(iw) = n
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! Otherwise it is the row with a zero pivot, or without a diagonal
    !! element.
  END SUBROUTINE MILU0
END INTERFACE

!----------------------------------------------------------------------------
!                                                         ILUGMRES@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-05-07
! summary: Solve a linear system with preconditioned GMRES
!
! Solves `A*x = b` with the restarted GMRES method. The matrix is in
! compressed sparse row (CSR) format. First call a factorization routine, for
! example [[ILUT]], to get the preconditioner. The routine applies it from the
! right.
!
! The iterations stop when the residual is small enough. Its 2-norm must be at
! most `eps` times the 2-norm of the initial residual.
!
! For [[ILUT]], drop tolerances of 0.001 to 0.005 and `lfil` from 5 to 10 are
! usually good values.
!
! If the preconditioned matrix is singular, the routine can stop before it
! converges. Then `ierr` is -3, and `sol` is the last valid solution.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Report `im` larger than 50 in `ierr`
!   - 2026-12-19: Return the last valid solution if the matrix is singular
!   - 2026-12-19: Check `maxits` at each iteration
!   - 2026-12-20: Renamed from `pgmres`
!   - 2026-12-20: Write the output with `Display`
!
! Formula:
!   $$ \| b - A x \|_2 \le \epsilon \| b - A x_0 \|_2 $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ILUGMRES_test_1.F90)
!
! See also: [[ILUT]], [[ILU0]], [[ILUK]], [[LUSolve]], [[CSRMatVec]],
! [[GMRES]]

INTERFACE
  MODULE SUBROUTINE ILUGMRES(n, im, rhs, sol, vv, eps, maxits, iout, aa, ja, &
    ia, alu, jlu, ju, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: im
    !! number of iterations before a restart, at most 50
    REAL(DFP), INTENT(INOUT) :: rhs(n)
    !! right-hand side `b`.
    !! The routine uses it as a work array, so it changes.
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! On return, it is the approximate solution.
    REAL(DFP), INTENT(INOUT) :: vv(n, *)
    !! work array, SIZE(vv) = (n, im + 1)
    REAL(DFP), INTENT(IN) :: eps
    !! relative tolerance for the residual
    INTEGER(I4B), INTENT(IN) :: maxits
    !! maximum number of iterations
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit number for printing the residual norms.
    !! If it is 0 or negative, the routine prints nothing.
    !! `NEWUNIT=` gives negative numbers, so do not use it here.
    REAL(DFP), INTENT(IN) :: aa(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `aa`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `aa` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(IN) :: alu(*)
    !! values of `L` and `U`, from a factorization routine
    INTEGER(I4B), INTENT(IN) :: jlu(*)
    !! row starts and column indices of `L` and `U`
    INTEGER(I4B), INTENT(IN) :: ju(n)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! 1 if it does not converge after `maxits` iterations.
    !! -1 if the initial residual is zero. The initial guess is the solution.
    !! -2 if `im` is larger than 50. The routine does nothing.
    !! -3 if the matrix is singular.
  END SUBROUTINE ILUGMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                                          LUSolve@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Solve a system with the LU factors
!
! Solves a system with the factors from [[ILUT]] or another factorization
! routine of this group. It does a forward solve with `L` and then a backward
! solve with `U`.
!
! `x` and `y` can be the same array, and [[ILUGMRES]] uses this. The Fortran
! standard does not allow it, but it works with `gfortran` and `-O3`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `lusol`
!
! Formula:
!   $$ x = U^{-1} L^{-1} y $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/LUSolve_test_1.F90)
!
! See also: [[LUTransposeSolve]], [[ILUT]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE LUSolve(n, y, x, alu, jlu, ju)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution
    REAL(DFP), INTENT(IN) :: alu(*)
    !! values of `L` and `U`, from a factorization routine
    INTEGER(I4B), INTENT(IN) :: jlu(*)
    !! row starts and column indices of `L` and `U`
    INTEGER(I4B), INTENT(IN) :: ju(*)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
  END SUBROUTINE LUSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                                 LUTransposeSolve@ILUMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Solve a system with the transposed LU factors
!
! Solves a system with the transpose of the factors from [[ILUT]] or another
! factorization routine of this group. It solves first with the transpose of
! `U` and then with the transpose of `L`.
!
! `x` and `y` can be the same array. The Fortran
! standard does not allow it, but it works with `gfortran` and `-O3`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `lutsol`
!
! Formula:
!   $$ x = L^{-T} U^{-T} y $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/LUTransposeSolve_test_1.F90)
!
! See also: [[LUSolve]], [[ILUT]]

INTERFACE
  MODULE SUBROUTINE LUTransposeSolve(n, y, x, alu, jlu, ju)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution
    REAL(DFP), INTENT(IN) :: alu(*)
    !! values of `L` and `U`, from a factorization routine
    INTEGER(I4B), INTENT(IN) :: jlu(*)
    !! row starts and column indices of `L` and `U`
    INTEGER(I4B), INTENT(IN) :: ju(*)
    !! start of each row of `U` in `alu` and `jlu`, SIZE(ju) = n
  END SUBROUTINE LUTransposeSolve
END INTERFACE

INTERFACE
  MODULE SUBROUTINE QuickSplit(a, ind, n, ncut)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: ncut
    REAL(DFP), INTENT(INOUT) :: a(n)
    INTEGER(I4B), INTENT(INOUT) :: ind(n)
  END SUBROUTINE QuickSplit
END INTERFACE

END MODULE Sparsekit_ILUMethods
