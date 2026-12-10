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

SUBMODULE(TriangleInterpolationUtility) OrthogonalBasisMethods
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalAll_
USE MappingUtility, ONLY: FromTriangle2Square_, &
                          FromLine2Line_

USE QuadrangleInterpolationUtility, ONLY: Dubiner_Quadrangle_, &
                                          DubinerGradient_Quadrangle_
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                       Dubiner_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Dubiner_Triangle1
INTEGER(I4B) :: nrow, ncol
CALL Dubiner_Triangle1_(order=order, xij=xij, reftriangle=reftriangle, &
                        ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE Dubiner_Triangle1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Dubiner_Triangle1_
REAL(DFP) :: x(SIZE(xij, 1), SIZE(xij, 2))
CALL FromTriangle2Square_(xin=xij, ans=x, from=reftriangle, to="B")
CALL Dubiner_Quadrangle_(order=order, xij=x, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE Dubiner_Triangle1_

!----------------------------------------------------------------------------
!                                                       Dubiner_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Dubiner_Triangle2
INTEGER(I4B) :: nrow, ncol
CALL Dubiner_Triangle2_(order=order, x=x, y=y, reftriangle=reftriangle, &
                        ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE Dubiner_Triangle2

!----------------------------------------------------------------------------
!                                                       Dubiner_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Dubiner_Triangle2_
REAL(DFP), ALLOCATABLE :: x0(:), y0(:)
INTEGER(I4B) :: ii, jj

ii = SIZE(x)
jj = SIZE(y)
ALLOCATE (x0(ii), y0(jj))

CALL FromLine2Line_(xin=x, ans=x0, from=refTriangle, to="B")
CALL FromLine2Line_(xin=y, ans=y0, from=refTriangle, to="B")

CALL Dubiner_Quadrangle_(order=order, x=x0, y=y0, ans=ans, nrow=nrow, &
                         ncol=ncol)
DEALLOCATE (x0, y0)
END PROCEDURE Dubiner_Triangle2_

!----------------------------------------------------------------------------
!                                           OrthogonalBasisGradient_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasisGradient_Triangle1
INTEGER(I4B) :: s(3)
CALL OrthogonalBasisGradient_Triangle1_(order=order, xij=xij, &
      reftriangle=reftriangle, ans=ans, tsize1=s(1), tsize2=s(2), tsize3=s(3))
END PROCEDURE OrthogonalBasisGradient_Triangle1

!----------------------------------------------------------------------------
!                                           OrthogonalBasisGradient_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasisGradient_Triangle1_
REAL(DFP), PARAMETER :: ymax = 1.0_DFP - SQRT(EPSILON(1.0_DFP))
!! largest y coordinate on the square, the chain rule divides by 1 - y
INTEGER(I4B) :: ii, s(2), jj, nrow, ncol
REAL(DFP) :: dP(SIZE(xij, 2), order + 1)
REAL(DFP) :: scale
!! derivative of the BIUNIT coordinates with respect to xij
REAL(DFP), ALLOCATABLE :: x(:, :)

s = SHAPE(xij)
ALLOCATE (x(s(1), s(2)))

scale = 2.0_DFP
IF (UpperCase(refTriangle(1:1)) .EQ. "B") scale = 1.0_DFP

CALL FromTriangle2Square_(xin=xij, ans=x, from=reftriangle, to="B")

! The gradient is a polynomial, so at the top vertex we use the value at a
! very close point.
x(2, :) = MIN(x(2, :), ymax)

CALL DubinerGradient_Quadrangle_(order=order, xij=x, ans=ans, tsize1=tsize1, &
                                 tsize2=tsize2, tsize3=tsize3)

! The first order + 1 functions depend only on y. The routine above scales
! their y derivative by (1 - y) / 2, so we compute it here.
CALL JacobiGradientEvalAll_(n=order, x=x(2, :), alpha=1.0_DFP, &
                            beta=0.0_DFP, ans=dP, nrow=nrow, ncol=ncol)
ans(1:nrow, 1:ncol, 2) = dP(1:nrow, 1:ncol)

DO CONCURRENT(ii=1:tsize2, jj=1:tsize1)

  ans(jj, ii, 1) = ans(jj, ii, 1) * 2.0_DFP * scale / (1.0_DFP - x(2, jj))
  ans(jj, ii, 2) = ans(jj, ii, 1) * (1.0_DFP + x(1, jj)) * 0.5_DFP &
                   + scale * ans(jj, ii, 2)
END DO

DEALLOCATE (x)

END PROCEDURE OrthogonalBasisGradient_Triangle1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE OrthogonalBasisMethods
