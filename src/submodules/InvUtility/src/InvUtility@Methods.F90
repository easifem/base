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

!> author: Vikas Sharma, Ph. D.
! date:         3 April 2021
! summary: Methods for determining determinent and inverse of small matrix

SUBMODULE(InvUtility) Methods
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Zero
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                        DET
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Det1
SELECT CASE (SIZE(A, 1))
CASE (1)
  Ans = A(1, 1)
CASE (2)
  Ans = A(1, 1) * A(2, 2) - A(1, 2) * A(2, 1)
CASE (3)
  Ans = A(1, 1) * (A(2, 2) * A(3, 3) - A(2, 3) * A(3, 2)) &
    & - A(1, 2) * (A(2, 1) * A(3, 3) - A(2, 3) * A(3, 1)) &
    & + A(1, 3) * (A(2, 1) * A(3, 2) - A(3, 1) * A(2, 2))
CASE (4)
  Ans = A(1, 1) * (A(2, 2) * (A(3, 3) * A(4, 4) - A(3, 4) * A(4, 3))&
    & + A(2, 3) * (A(3, 4) * A(4, 2) - A(3, 2) * A(4, 4)) &
    & + A(2, 4) * (A(3, 2) * A(4, 3) &
    & - A(3, 3) * A(4, 2))) - A(1, 2) * (A(2, 1) * (A(3, 3) * A(4, 4) &
& - A(3, 4) * A(4, 3)) + A(2, 3) * (A(3, 4) * A(4, 1) - A(3, 1) * A(4, 4)) &
    & + A(2, 4) * (A(3, 1) * A(4, 3) - A(3, 3) * A(4, 1))) &
    & + A(1, 3) * (A(2, 1) * (A(3, 2) * A(4, 4) - A(3, 4) * A(4, 2)) &
    & + A(2, 2) * (A(3, 4) * A(4, 1) &
& - A(3, 1) * A(4, 4)) + A(2, 4) * (A(3, 1) * A(4, 2) - A(3, 2) * A(4, 1))) &
    & - A(1, 4) * (A(2, 1) * (A(3, 2) * A(4, 3) - A(3, 3) * A(4, 2)) &
    & + A(2, 2) * (A(3, 3) * A(4, 1) - A(3, 1) * A(4, 3)) &
    & + A(2, 3) * (A(3, 1) * A(4, 2) - A(3, 2) * A(4, 1)))
CASE (5)
  Ans = det_2d_5(a)
CASE DEFAULT
  ! size 0 or larger than 5: Gaussian elimination
  Ans = det_general(A)
END SELECT
END PROCEDURE obj_Det1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

PURE FUNCTION det_2d_5(a) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(5, 5)
  REAL(DFP) :: ans
  !!
  REAL(DFP) :: b(4, 4)
  INTEGER(I4B) :: i
  INTEGER(I4B) :: inc
  INTEGER(I4B) :: j
  INTEGER(I4B) :: k
  !
  !  Expand the determinant into the sum of the determinants of the
  !  five 4 by 4 matrices created by dropping row 1, and column k.
  !
  ans = 0.0_DFP
  !
  DO k = 1, 5
    DO i = 1, 4
      DO j = 1, 4
        IF (j < k) THEN
          inc = 0
        ELSE
          inc = 1
        END IF
        b(i, j) = a(i + 1, j + inc)
      END DO
    END DO
    !!
    ans = ans + (-1)**(k + 1) * a(1, k) * obj_Det1(b)
    !!
  END DO
END FUNCTION det_2d_5

!----------------------------------------------------------------------------
!                                                                        DET
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Det2
INTEGER(I4B) :: i, n
n = SIZE(A, 3)
ALLOCATE (Ans(n))
DO i = 1, n
  Ans(i) = Det(A(:, :, i))
END DO
END PROCEDURE obj_Det2

!----------------------------------------------------------------------------
!                                                                        Inv
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Inv1
! b(i, j) = A(i, j) / r(i) / c(j)
REAL(DFP) :: b(SIZE(A, 1), SIZE(A, 1)), invb(SIZE(A, 1), SIZE(A, 1))
REAL(DFP) :: r(SIZE(A, 1)), c(SIZE(A, 1))
INTEGER(I4B) :: n, i, j

n = SIZE(A, 1)

! Scale each row, and then each column, so that its largest entry is
! between 1 and 2. Then the test for a singular matrix does not depend
! on the scale of A. The factors are powers of 2, so the scaling adds no
! round-off error.
DO i = 1, n
  r(i) = MAXVAL(ABS(A(i, 1:n)))
  IF (r(i) .LE. 0.0_DFP) THEN
    invA(1:n, 1:n) = 0.0_DFP
    RETURN
  END IF
  r(i) = SCALE(1.0_DFP, EXPONENT(r(i)) - 1)
  b(i, :) = A(i, 1:n) / r(i)
END DO

DO j = 1, n
  c(j) = MAXVAL(ABS(b(:, j)))
  IF (c(j) .LE. 0.0_DFP) THEN
    invA(1:n, 1:n) = 0.0_DFP
    RETURN
  END IF
  c(j) = SCALE(1.0_DFP, EXPONENT(c(j)) - 1)
  b(:, j) = b(:, j) / c(j)
END DO

CALL inv_scaled(b, invb)

DO j = 1, n
  DO i = 1, n
    invA(i, j) = invb(i, j) / r(j) / c(i)
  END DO
END DO
END PROCEDURE obj_Inv1

!----------------------------------------------------------------------------
!                                                                inv_scaled
!----------------------------------------------------------------------------

! Inverse of a matrix with entries scaled by obj_Inv1. A singular matrix
! gives zero. A and invA have the same shape: obj_Inv1 handles an invA that
! is larger than A.

PURE SUBROUTINE inv_scaled(A, invA)
REAL(DFP), INTENT(IN) :: A(:, :)
REAL(DFP), INTENT(INOUT) :: invA(:, :)
REAL(DFP) :: d, co(4, 4)

SELECT CASE (SIZE(A, 1))
CASE (1)
  d = det(A)
  IF (ABS(d) .LT. ZERO) THEN
    invA = 0.0_DFP
  ELSE
    invA = 1.0_DFP / d
  END IF

CASE (2)
  d = det(A)
  IF (ABS(d) .LT. ZERO) THEN
    invA = 0.0_DFP
  ELSE
    invA(1, 1) = A(2, 2) / d
    invA(1, 2) = -A(1, 2) / d
    invA(2, 1) = -A(2, 1) / d
    invA(2, 2) = A(1, 1) / d
  END IF
CASE (3)
  d = det(A)
  IF (ABS(d) .LT. ZERO) THEN
    invA = 0.0_DFP
  ELSE
    co(1, 1) = (A(2, 2) * A(3, 3) - A(2, 3) * A(3, 2))
    co(1, 2) = -(A(2, 1) * A(3, 3) - A(2, 3) * A(3, 1))
    co(1, 3) = +(A(2, 1) * A(3, 2) - A(2, 2) * A(3, 1))
    co(2, 1) = -(A(1, 2) * A(3, 3) - A(1, 3) * A(3, 2))
    co(2, 2) = +(A(1, 1) * A(3, 3) - A(1, 3) * A(3, 1))
    co(2, 3) = -(A(1, 1) * A(3, 2) - A(1, 2) * A(3, 1))
    co(3, 1) = +(A(1, 2) * A(2, 3) - A(1, 3) * A(2, 2))
    co(3, 2) = -(A(1, 1) * A(2, 3) - A(1, 3) * A(2, 1))
    co(3, 3) = +(A(1, 1) * A(2, 2) - A(1, 2) * A(2, 1))
    invA = TRANSPOSE(co(1:3, 1:3)) / d
  END IF

CASE (4)

  d = det(A)
  IF (ABS(d) .LT. ZERO) THEN
    invA = 0.0_DFP
  ELSE
    co(1, 1) = A(2, 2) * (A(3, 3) * A(4, 4) - A(3, 4) * A(4, 3)) + &
               A(2, 3) * (A(3, 4) * A(4, 2) - A(3, 2) * A(4, 4)) + &
               A(2, 4) * (A(3, 2) * A(4, 3) - A(3, 3) * A(4, 2))
    co(1, 2) = A(2, 1) * (A(3, 4) * A(4, 3) - A(3, 3) * A(4, 4)) + &
               A(2, 3) * (A(3, 1) * A(4, 4) - A(3, 4) * A(4, 1)) + &
               A(2, 4) * (A(3, 3) * A(4, 1) - A(3, 1) * A(4, 3))
    co(1, 3) = A(2, 1) * (A(3, 2) * A(4, 4) - A(3, 4) * A(4, 2)) + &
               A(2, 2) * (A(3, 4) * A(4, 1) - A(3, 1) * A(4, 4)) + &
               A(2, 4) * (A(3, 1) * A(4, 2) - A(3, 2) * A(4, 1))
    co(1, 4) = A(2, 1) * (A(3, 3) * A(4, 2) - A(3, 2) * A(4, 3)) + &
               A(2, 2) * (A(3, 1) * A(4, 3) - A(3, 3) * A(4, 1)) + &
               A(2, 3) * (A(3, 2) * A(4, 1) - A(3, 1) * A(4, 2))
    co(2, 1) = A(1, 2) * (A(3, 4) * A(4, 3) - A(3, 3) * A(4, 4)) + &
               A(1, 3) * (A(3, 2) * A(4, 4) - A(3, 4) * A(4, 2)) + &
               A(1, 4) * (A(3, 3) * A(4, 2) - A(3, 2) * A(4, 3))
    co(2, 2) = A(1, 1) * (A(3, 3) * A(4, 4) - A(3, 4) * A(4, 3)) + &
               A(1, 3) * (A(3, 4) * A(4, 1) - A(3, 1) * A(4, 4)) + &
               A(1, 4) * (A(3, 1) * A(4, 3) - A(3, 3) * A(4, 1))
    co(2, 3) = A(1, 1) * (A(3, 4) * A(4, 2) - A(3, 2) * A(4, 4)) + &
               A(1, 2) * (A(3, 1) * A(4, 4) - A(3, 4) * A(4, 1)) + &
               A(1, 4) * (A(3, 2) * A(4, 1) - A(3, 1) * A(4, 2))
    co(2, 4) = A(1, 1) * (A(3, 2) * A(4, 3) - A(3, 3) * A(4, 2)) + &
               A(1, 2) * (A(3, 3) * A(4, 1) - A(3, 1) * A(4, 3)) + &
               A(1, 3) * (A(3, 1) * A(4, 2) - A(3, 2) * A(4, 1))
    co(3, 1) = A(1, 2) * (A(2, 3) * A(4, 4) - A(2, 4) * A(4, 3)) + &
               A(1, 3) * (A(2, 4) * A(4, 2) - A(2, 2) * A(4, 4)) + &
               A(1, 4) * (A(2, 2) * A(4, 3) - A(2, 3) * A(4, 2))
    co(3, 2) = A(1, 1) * (A(2, 4) * A(4, 3) - A(2, 3) * A(4, 4)) + &
               A(1, 3) * (A(2, 1) * A(4, 4) - A(2, 4) * A(4, 1)) + &
               A(1, 4) * (A(2, 3) * A(4, 1) - A(2, 1) * A(4, 3))
    co(3, 3) = A(1, 1) * (A(2, 2) * A(4, 4) - A(2, 4) * A(4, 2)) + &
               A(1, 2) * (A(2, 4) * A(4, 1) - A(2, 1) * A(4, 4)) + &
               A(1, 4) * (A(2, 1) * A(4, 2) - A(2, 2) * A(4, 1))
    co(3, 4) = A(1, 1) * (A(2, 3) * A(4, 2) - A(2, 2) * A(4, 3)) + &
               A(1, 2) * (A(2, 1) * A(4, 3) - A(2, 3) * A(4, 1)) + &
               A(1, 3) * (A(2, 2) * A(4, 1) - A(2, 1) * A(4, 2))
    co(4, 1) = A(1, 2) * (A(2, 4) * A(3, 3) - A(2, 3) * A(3, 4)) + &
               A(1, 3) * (A(2, 2) * A(3, 4) - A(2, 4) * A(3, 2)) + &
               A(1, 4) * (A(2, 3) * A(3, 2) - A(2, 2) * A(3, 3))
    co(4, 2) = A(1, 1) * (A(2, 3) * A(3, 4) - A(2, 4) * A(3, 3)) + &
               A(1, 3) * (A(2, 4) * A(3, 1) - A(2, 1) * A(3, 4)) + &
               A(1, 4) * (A(2, 1) * A(3, 3) - A(2, 3) * A(3, 1))
    co(4, 3) = A(1, 1) * (A(2, 4) * A(3, 2) - A(2, 2) * A(3, 4)) + &
               A(1, 2) * (A(2, 1) * A(3, 4) - A(2, 4) * A(3, 1)) + &
               A(1, 4) * (A(2, 2) * A(3, 1) - A(2, 1) * A(3, 2))
    co(4, 4) = A(1, 1) * (A(2, 2) * A(3, 3) - A(2, 3) * A(3, 2)) + &
               A(1, 2) * (A(2, 3) * A(3, 1) - A(2, 1) * A(3, 3)) + &
               A(1, 3) * (A(2, 1) * A(3, 2) - A(2, 2) * A(3, 1))
    invA = TRANSPOSE(co) / d
  END IF

CASE DEFAULT
  ! larger than 4: Gauss-Jordan elimination
  CALL inv_general(A, invA)

END SELECT

END SUBROUTINE inv_scaled

!----------------------------------------------------------------------------
!                                                                        Inv
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Inv2
! define internal variables
INTEGER(I4B) :: i, n
n = SIZE(A, 3)
DO i = 1, n
  CALL Inv(invA=invA(:, :, i), A=A(:, :, i))
END DO
END PROCEDURE obj_Inv2

!----------------------------------------------------------------------------
!                                                               det_general
!----------------------------------------------------------------------------

! Determinant of the n x n matrix a(1:n, 1:n), n = SIZE(a, 1), by
! Gaussian elimination with partial pivoting. For n = 0 it is 1.

PURE FUNCTION det_general(a) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :)
  REAL(DFP) :: ans
  REAL(DFP) :: lu(SIZE(a, 1), SIZE(a, 1)), tmp(SIZE(a, 1)), f
  INTEGER(I4B) :: n, i, j, p

  n = SIZE(a, 1)
  lu = a(1:n, 1:n)
  ans = 1.0_DFP

  DO j = 1, n
    p = j - 1 + MAXLOC(ABS(lu(j:n, j)), 1)
    IF (lu(p, j) .EQ. 0.0_DFP) THEN
      ans = 0.0_DFP
      RETURN
    END IF
    IF (p .NE. j) THEN
      tmp = lu(j, :)
      lu(j, :) = lu(p, :)
      lu(p, :) = tmp
      ans = -ans
    END IF
    ans = ans * lu(j, j)
    DO i = j + 1, n
      f = lu(i, j) / lu(j, j)
      lu(i, j:n) = lu(i, j:n) - f * lu(j, j:n)
    END DO
  END DO
END FUNCTION det_general

!----------------------------------------------------------------------------
!                                                               inv_general
!----------------------------------------------------------------------------

! Inverse of the n x n matrix a(1:n, 1:n) by Gauss-Jordan elimination
! with partial pivoting. The entries of a are scaled by obj_Inv1. The
! matrix is treated as singular when a pivot is below 10 * n * Zero, and
! then invA(1:n, 1:n) is zero. The pivots are tested, not the
! determinant, because it gets small with n for regular matrices too.

PURE SUBROUTINE inv_general(a, invA)
  REAL(DFP), INTENT(IN) :: a(:, :)
  REAL(DFP), INTENT(INOUT) :: invA(:, :)
  REAL(DFP) :: w(SIZE(a, 1), 2 * SIZE(a, 1)), tmp(2 * SIZE(a, 1)), tol
  INTEGER(I4B) :: n, i, j, p

  n = SIZE(a, 1)
  tol = 10.0_DFP * REAL(n, DFP) * ZERO

  w = 0.0_DFP
  w(:, 1:n) = a(1:n, 1:n)
  DO i = 1, n
    w(i, n + i) = 1.0_DFP
  END DO

  DO j = 1, n
    p = j - 1 + MAXLOC(ABS(w(j:n, j)), 1)
    IF (ABS(w(p, j)) .LT. tol) THEN
      invA(1:n, 1:n) = 0.0_DFP
      RETURN
    END IF
    IF (p .NE. j) THEN
      tmp = w(j, :)
      w(j, :) = w(p, :)
      w(p, :) = tmp
    END IF
    w(j, :) = w(j, :) / w(j, j)
    DO i = 1, n
      IF (i .NE. j) w(i, :) = w(i, :) - w(i, j) * w(j, :)
    END DO
  END DO

  invA(1:n, 1:n) = w(:, n + 1:2 * n)
END SUBROUTINE inv_general

END SUBMODULE Methods
