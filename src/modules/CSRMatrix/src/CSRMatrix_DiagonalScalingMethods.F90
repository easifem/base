! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

MODULE CSRMatrix_DiagonalScalingMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: DiagonalScaling

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Scales a CSR matrix by its own diagonal.
!
! This routine reads the diagonal `D` of `obj`. It then divides the
! entries of `obj` by a function of `D`, as set by `side` and `OPERATOR`.
! The entries of `obj` change in place.
!
! The routine reads the diagonal before it changes any entry. The
! scaling therefore uses the original diagonal.
!
! The values of `side` are `"LEFT"`, `"RIGHT"` and `"BOTH"`. The
! values of `OPERATOR` are `"SQRT"` and `"NONE"`. Both arguments are
! matched without regard to case. With `OPERATOR="SQRT"`, the routine
! divides entry `A(i,j)` by:
!
! - `SQRT(ABS(D(i)))` for `"LEFT"`;
! - `SQRT(ABS(D(j)))` for `"RIGHT"`;
! - `SQRT(ABS(D(i) * D(j)))` for `"BOTH"`.
!
! With `OPERATOR="NONE"`, the routine divides entry `A(i,j)` by:
!
! - `D(i)` for `"LEFT"`;
! - `D(j)` for `"RIGHT"`;
! - `D(i) * D(j)` for `"BOTH"`.
!
! If `obj` is symmetric and has a positive diagonal, `"BOTH"` with
! `"SQRT"` gives a matrix with unit diagonal.
!
! @note
! An unknown `side` or `OPERATOR` leaves `obj` unchanged. In a Debug
! build the routine prints an error message.
! @endnote
!
! @note
! If the scale factor of an entry is zero, the routine leaves the entry
! unchanged. This rule holds for every `side` and `OPERATOR`. A row
! without a stored diagonal entry has `D(i) = 0`, so its factor is zero.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/DiagonalScaling_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/DiagonalScaling_test_3.F90)
!   a row without a stored diagonal entry
!
! See also: [[csrmat_DiagonalScaling_2]]

INTERFACE
  MODULE SUBROUTINE csrmat_DiagonalScaling_1(obj, side, OPERATOR)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! The matrix to scale. A row without a stored diagonal entry
    !! has `D(i) = 0`.
    CHARACTER(*), INTENT(IN) :: side
    !! Side to scale: `"LEFT"`, `"RIGHT"` or `"BOTH"`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: OPERATOR
    !! Function of the diagonal to divide by: `"SQRT"` or `"NONE"`.
    !! Default is `"SQRT"`.
  END SUBROUTINE csrmat_DiagonalScaling_1
END INTERFACE

INTERFACE DiagonalScaling
  MODULE PROCEDURE csrmat_DiagonalScaling_1
END INTERFACE DiagonalScaling

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Scales a CSR matrix by a given diagonal.
!
! This routine divides the entries of `obj` by a function of the vector
! `diag`, as set by `side` and `OPERATOR`. The entries of `obj` change
! in place.
!
! The values of `side` are `"LEFT"`, `"RIGHT"` and `"BOTH"`. The
! values of `OPERATOR` are `"SQRT"` and `"NONE"`. Both arguments are
! matched without regard to case. With `OPERATOR="SQRT"`, the routine
! divides entry `A(i,j)` by:
!
! - `SQRT(ABS(diag(i)))` for `"LEFT"`;
! - `SQRT(ABS(diag(j)))` for `"RIGHT"`;
! - `SQRT(ABS(diag(i) * diag(j)))` for `"BOTH"`.
!
! With `OPERATOR="NONE"`, the routine divides entry `A(i,j)` by:
!
! - `diag(i)` for `"LEFT"`;
! - `diag(j)` for `"RIGHT"`;
! - `diag(i) * diag(j)` for `"BOTH"`.
!
! @note
! An unknown `side` or `OPERATOR` leaves `obj` unchanged. In a Debug
! build the routine prints an error message.
! @endnote
!
! @note
! If the scale factor of an entry is zero, the routine leaves the entry
! unchanged. This rule holds for every `side` and `OPERATOR`, so a zero
! entry in `diag` never gives a division by zero.
! @endnote
!
! @note
! `diag` needs at least `nrow` entries for `"LEFT"`, `ncol` entries for
! `"RIGHT"` and `MAX(nrow, ncol)` entries for `"BOTH"`. In a Debug build
! a shorter `diag` gives an error message and leaves `obj` unchanged.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/DiagonalScaling_test_1.F90)
! - [test 4](|base|CSRMatrix/examples/DiagonalScaling_test_4.F90)
!   `side` and `OPERATOR` in lower and mixed case
! - [test 5](|base|CSRMatrix/examples/DiagonalScaling_test_5.F90)
!   `diag` shorter than needed (Debug build)
!
! See also: [[csrmat_DiagonalScaling_1]]

INTERFACE
  MODULE SUBROUTINE csrmat_DiagonalScaling_2(obj, side, diag, OPERATOR)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! The matrix to scale.
    CHARACTER(*), INTENT(IN) :: side
    !! Side to scale: `"LEFT"`, `"RIGHT"` or `"BOTH"`.
    REAL(DFP), INTENT(IN) :: diag(:)
    !! Scaling vector. `"LEFT"` reads `diag(i)` for each row `i`;
    !! `"RIGHT"` reads `diag(j)` for each column `j`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: OPERATOR
    !! Function of `diag` to divide by: `"SQRT"` or `"NONE"`.
    !! Default is `"SQRT"`.
  END SUBROUTINE csrmat_DiagonalScaling_2
END INTERFACE

INTERFACE DiagonalScaling
  MODULE PROCEDURE csrmat_DiagonalScaling_2
END INTERFACE DiagonalScaling

END MODULE CSRMatrix_DiagonalScalingMethods
