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

SUBMODULE(Line_Method) Methods
USE SwapUtility, ONLY: Swap
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE line_exp_is_degenerate_nd
ans = (ALL(p1(1:dim_num) == p2(1:dim_num)))
END PROCEDURE line_exp_is_degenerate_nd

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE line_exp2imp_2d
INTEGER(i4b), PARAMETER :: dim_num = 2
REAL(dfp) :: norm

! a degenerate line gets a = b = c = 0
IF (line_exp_is_degenerate_nd(dim_num, p1, p2)) THEN
  a = 0.0_DFP
  b = 0.0_DFP
  c = 0.0_DFP
  RETURN
END IF

a = p2(2) - p1(2)
b = p1(1) - p2(1)
c = p2(1) * p1(2) - p1(1) * p2(2)

! unit normal form: (a, b) has length one
norm = HYPOT(a, b)

IF (0.0_DFP < norm) THEN
  a = a / norm
  b = b / norm
  c = c / norm
END IF

IF (a < 0.0_DFP) THEN
  a = -a
  b = -b
  c = -c
END IF

END PROCEDURE line_exp2imp_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE line_imp_is_degenerate_2d
ans = (a * a + b * b == 0.0_DFP)
END PROCEDURE line_imp_is_degenerate_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE lines_imp_int_2d
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: a(dim_num, dim_num + 1)
INTEGER(I4B) :: info
!
p(1:dim_num) = 0.0_DFP
!
!  Refuse to handle degenerate lines.
!
IF (line_imp_is_degenerate_2d(a1, b1, c1)) THEN
  ival = -1
  RETURN
END IF
!
IF (line_imp_is_degenerate_2d(a2, b2, c2)) THEN
  ival = -2
  RETURN
END IF
!
!  Set up and solve a linear system.
!
a(1, 1) = a1
a(1, 2) = b1
a(1, 3) = -c1
a(2, 1) = a2
a(2, 2) = b2
a(2, 3) = -c2
!
CALL r8mat_solve(2, 1, a, info)
!
!  If the inverse exists, then the lines intersect at the solution point.
!
IF (info == 0) THEN

  ival = 1
  p(1:dim_num) = a(1:dim_num, 3)
!
!  If the inverse does not exist, then the lines are parallel
!  or coincident.  Check for parallelism by seeing if the
!  C entries are in the same ratio as the A or B entries.
!
ELSE
  ival = 0
  IF (a1 == 0.0_DFP) THEN
    IF (b2 * c1 == c2 * b1) THEN
      ival = 2
    END IF
  ELSE
    IF (a2 * c1 == c2 * a1) THEN
      ival = 2
    END IF
  END IF
END IF
!
END PROCEDURE lines_imp_int_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE line_exp_perp_2d
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: bot
REAL(DFP) :: t
!
flag = .FALSE.
IF (line_exp_is_degenerate_nd(dim_num, p1, p2)) THEN
  flag = .TRUE.
  p4(1:2) = 1.0E+30_DFP
  RETURN
END IF
!
bot = SUM((p2(1:dim_num) - p1(1:dim_num))**2)
!
!  (P3-P1) dot (P2-P1) = Norm(P3-P1) * Norm(P2-P1) * Cos(Theta).
!
!  (P3-P1) dot (P2-P1) / Norm(P3-P1)^2 = normalized coordinate T
!  of the projection of (P3-P1) onto (P2-P1).
!
t = SUM((p1(1:dim_num) - p3(1:dim_num)) &
        * (p1(1:dim_num) - p2(1:dim_num))) / bot
!
p4(1:dim_num) = p1(1:dim_num) + t * (p2(1:dim_num) - p1(1:dim_num))
!
END PROCEDURE line_exp_perp_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE lines_exp_int_2d
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: a1
REAL(DFP) :: a2
REAL(DFP) :: b1
REAL(DFP) :: b2
REAL(DFP) :: c1
REAL(DFP) :: c2
LOGICAL(LGT) :: point_1
LOGICAL(LGT) :: point_2
!
ival = 0
p(1:dim_num) = 0.0_DFP
!
!  Check whether either line is a point.
!
IF (ALL(p1(1:dim_num) == p2(1:dim_num))) THEN
  point_1 = .TRUE.
ELSE
  point_1 = .FALSE.
END IF

IF (ALL(q1(1:dim_num) == q2(1:dim_num))) THEN
  point_2 = .TRUE.
ELSE
  point_2 = .FALSE.
END IF
!
!  Convert the lines to ABC format.
!
IF (.NOT. point_1) THEN
  CALL line_exp2imp_2d(p1, p2, a1, b1, c1)
END IF

IF (.NOT. point_2) THEN
  CALL line_exp2imp_2d(q1, q2, a2, b2, c2)
END IF
!
!  Search for intersection of the lines.
!
IF (point_1 .AND. point_2) THEN
  IF (ALL(p1(1:dim_num) == q1(1:dim_num))) THEN
    ival = 1
    p(1:dim_num) = p1(1:dim_num)
  END IF
ELSE IF (point_1) THEN
  ! the implicit form is a*x + b*y + c = 0
  IF (is_on_line(a2, b2, c2, p1)) THEN
    ival = 1
    p(1:dim_num) = p1(1:dim_num)
  END IF
ELSE IF (point_2) THEN
  IF (is_on_line(a1, b1, c1, q1)) THEN
    ival = 1
    p(1:dim_num) = q1(1:dim_num)
  END IF
ELSE
  CALL lines_imp_int_2d(a1, b1, c1, a2, b2, c2, ival, p)
END IF

CONTAINS

PURE FUNCTION is_on_line(a, b, c, x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a
  !! coefficient of x
  REAL(DFP), INTENT(IN) :: b
  !! coefficient of y
  REAL(DFP), INTENT(IN) :: c
  !! constant term
  REAL(DFP), INTENT(IN) :: x(2)
  !! point to test
  LOGICAL(LGT) :: ans
  !! true if a*x(1) + b*x(2) + c is zero up to rounding

  REAL(DFP), PARAMETER :: tol = 100.0_DFP * EPSILON(1.0_DFP)
  REAL(DFP) :: scale

  ! the residual is compared with the size of its terms
  scale = ABS(a * x(1)) + ABS(b * x(2)) + ABS(c)
  ans = ABS(a * x(1) + b * x(2) + c) .LE. tol * scale
END FUNCTION is_on_line

END PROCEDURE lines_exp_int_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE segment_point_dist_2d
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: bot
REAL(DFP) :: pn(dim_num)
REAL(DFP) :: t
!
!  If the line segment is actually a point, then the answer is easy.
!
IF (ALL(p1(1:dim_num) == p2(1:dim_num))) THEN
  t = 0.0_DFP
ELSE
  bot = SUM((p2(1:dim_num) - p1(1:dim_num))**2)
  t = SUM((p(1:dim_num) - p1(1:dim_num)) &
          * (p2(1:dim_num) - p1(1:dim_num))) / bot
  t = MAX(t, 0.0_DFP)
  t = MIN(t, 1.0_DFP)
END IF
!
pn(1:dim_num) = p1(1:dim_num) + t * (p2(1:dim_num) - p1(1:dim_num))
dist = SQRT(SUM((p(1:dim_num) - pn(1:dim_num))**2))
END PROCEDURE segment_point_dist_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE segment_point_dist_3d
INTEGER(I4B), PARAMETER :: dim_num = 3
REAL(DFP) :: bot
REAL(DFP) :: pn(dim_num)
REAL(DFP) :: t
!
!  If the line segment is actually a point, then the answer is easy.
!
IF (ALL(p1(1:dim_num) == p2(1:dim_num))) THEN
  t = 0.0_DFP
ELSE
  bot = SUM((p2(1:dim_num) - p1(1:dim_num))**2)
  t = SUM((p(1:dim_num) - p1(1:dim_num)) &
          * (p2(1:dim_num) - p1(1:dim_num))) / bot
  t = MAX(t, 0.0_DFP)
  t = MIN(t, 1.0_DFP)
END IF

pn(1:dim_num) = p1(1:dim_num) + t * (p2(1:dim_num) - p1(1:dim_num))
dist = SQRT(SUM((p(1:dim_num) - pn(1:dim_num))**2))
END PROCEDURE segment_point_dist_3d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE line_exp_point_dist_signed_2d
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: a
REAL(DFP) :: b
REAL(DFP) :: c
!
!  If the explicit line degenerates to a point, the computation is easy.
!
IF (line_exp_is_degenerate_nd(dim_num, p1, p2)) THEN
  dist_signed = SQRT(SUM((p1(1:dim_num) - p(1:dim_num))**2))
!
!  Convert the explicit line to the implicit form A * P(1) + B * P(2) + C = 0.
!  This makes the computation of the signed distance to (X,Y) easy.
!
ELSE
  a = p2(2) - p1(2)
  b = p1(1) - p2(1)
  c = p2(1) * p1(2) - p1(1) * p2(2)
  dist_signed = (a * p(1) + b * p(2) + c) / SQRT(a * a + b * b)
END IF
END PROCEDURE line_exp_point_dist_signed_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE segment_point_near_2d
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: bot
!
!  If the line segment is actually a point, then the answer is easy.
!
IF (ALL(p1(1:dim_num) == p2(1:dim_num))) THEN
  t = 0.0_DFP
ELSE
  bot = SUM((p2(1:dim_num) - p1(1:dim_num))**2)
  t = SUM((p(1:dim_num) - p1(1:dim_num)) &
          * (p2(1:dim_num) - p1(1:dim_num))) / bot
  t = MAX(t, 0.0_DFP)
  t = MIN(t, 1.0_DFP)
END IF
!
pn(1:dim_num) = p1(1:dim_num) + t * (p2(1:dim_num) - p1(1:dim_num))
dist = SQRT(SUM((p(1:dim_num) - pn(1:dim_num))**2))
END PROCEDURE segment_point_near_2d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 28 Aug 2022
! summary: r8mat solve
!
!# Introduction
!
!    Input, INTEGER(I4B) N, the order of the matrix.
!
!    Input, INTEGER(I4B) RHS_NUM, the number of right hand sides.
!    RHS_NUM must be at least 0.
!
!    Input/output, REAL(DFP) A(N,N+rhs_num), contains in rows and
!    columns 1 to N the coefficient matrix, and in columns N+1 through
!    N+rhs_num, the right hand sides.  On output, the coefficient matrix
!    area has been destroyed, while the right hand sides have
!    been overwritten with the corresponding solutions.
!
!    Output, INTEGER(I4B) INFO, singularity flag.
!    0, the matrix was not singular, the solutions were computed;
!    J, factorization failed on step J, and the solutions could not
!    be computed.

PURE SUBROUTINE r8mat_solve(n, rhs_num, a, info)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B), INTENT(IN) :: rhs_num
  REAL(DFP), INTENT(INOUT) :: a(n, n + rhs_num)
  INTEGER(I4B), INTENT(OUT) :: info
  !!
  REAL(DFP) :: apivot
  REAL(DFP) :: factor
  INTEGER(I4B) :: i
  INTEGER(I4B) :: ipivot
  INTEGER(I4B) :: j
  !!
  info = 0
  !!
  DO j = 1, n
    !
    !  Choose a pivot row.
    !
    ipivot = j
    apivot = a(j, j)
    !
    DO i = j + 1, n
      IF (ABS(apivot) < ABS(a(i, j))) THEN
        apivot = a(i, j)
        ipivot = i
      END IF
    END DO
    !
    IF (apivot == 0.0_DFP) THEN
      info = j
      RETURN
    END IF
    !
    !  Interchange.
    !
    DO i = 1, n + rhs_num
      CALL Swap(a(ipivot, i), a(j, i))
    END DO
    !
    !  A(J,J) becomes 1.
    !
    a(j, j) = 1.0_DFP
    a(j, j + 1:n + rhs_num) = a(j, j + 1:n + rhs_num) / apivot
    !
    !  A(I,J) becomes 0.
    !
    DO i = 1, n
      IF (i /= j) THEN
        factor = a(i, j)
        a(i, j) = 0.0_DFP
        a(i,j+1:n+rhs_num) = a(i,j+1:n+rhs_num) - factor * a(j,j+1:n+rhs_num)
      END IF
    END DO
  END DO
END SUBROUTINE r8mat_solve

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
