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

SUBMODULE(QuadrangleInterpolationUtility) QuadratureMethods
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line, &
                                    QuadraturePoint_Line_
USE MappingUtility, ONLY: FromBiUnitQuadrangle2Quadrangle_, &
                          FromBiUnitQuadrangle2UnitQuadrangle_, &
                          JacobianQuadrangle
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                               QuadratureNumber_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadratureNumber_Quadrangle
ans(1) = QuadratureNumber_Line(order=p, quadType=quadType1)
ans(2) = QuadratureNumber_Line(order=q, quadType=quadType2)
END PROCEDURE QuadratureNumber_Quadrangle

!----------------------------------------------------------------------------
!                                              QuadraturePoint_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Quadrangle1
INTEGER(I4B) :: nips(1), nrow, ncol

nips(1) = QuadratureNumber_Line(order=order, quadType=quadType)

IF (PRESENT(xij)) THEN
  nrow = MAX(SIZE(xij, 1), 2)
ELSE
  nrow = 2
END IF

nrow = nrow + 1
ncol = nips(1) * nips(1)

ALLOCATE (ans(1:nrow, 1:ncol))

CALL QuadraturePoint_Quadrangle1_(nipsx=nips, nipsy=nips, &
        quadType1=quadType, quadType2=quadType, refQuadrangle=refQuadrangle, &
            xij=xij, alpha1=alpha, beta1=beta, lambda1=lambda, alpha2=alpha, &
                    beta2=beta, lambda2=lambda, ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE QuadraturePoint_Quadrangle1

!----------------------------------------------------------------------------
!                                             QuadraturePoint_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Quadrangle2
INTEGER(I4B) :: nipsx(1), nipsy(1), nrow, ncol

nipsx(1) = QuadratureNumber_Line(order=p, quadType=quadType1)
nipsy(1) = QuadratureNumber_Line(order=q, quadType=quadType2)

IF (PRESENT(xij)) THEN
  nrow = MAX(SIZE(xij, 1), 2)
ELSE
  nrow = 2
END IF

nrow = nrow + 1
ncol = nipsx(1) * nipsy(1)

ALLOCATE (ans(1:nrow, 1:ncol))

CALL QuadraturePoint_Quadrangle1_(nipsx=nipsx, nipsy=nipsy, &
      quadType1=quadType1, quadType2=quadType2, refQuadrangle=refQuadrangle, &
        xij=xij, alpha1=alpha1, beta1=beta1, lambda1=lambda1, alpha2=alpha2, &
                  beta2=beta2, lambda2=lambda2, ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE QuadraturePoint_Quadrangle2

!----------------------------------------------------------------------------
!                                                 QuadraturePoint_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Quadrangle3
INTEGER(I4B) :: nrow, ncol

IF (PRESENT(xij)) THEN
  nrow = MAX(SIZE(xij, 1), 2)
ELSE
  nrow = 2
END IF

nrow = nrow + 1
ncol = nips(1) * nips(1)

ALLOCATE (ans(1:nrow, 1:ncol))

CALL QuadraturePoint_Quadrangle1_(nipsx=nips, nipsy=nips, &
        quadType1=quadType, quadType2=quadType, refQuadrangle=refQuadrangle, &
            xij=xij, alpha1=alpha, beta1=beta, lambda1=lambda, alpha2=alpha, &
                    beta2=beta, lambda2=lambda, ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE QuadraturePoint_Quadrangle3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Quadrangle4
INTEGER(I4B) :: nrow, ncol

IF (PRESENT(xij)) THEN
  nrow = MAX(SIZE(xij, 1), 2)
ELSE
  nrow = 2
END IF

nrow = nrow + 1
ncol = nipsx(1) * nipsy(1)

ALLOCATE (ans(1:nrow, 1:ncol))

CALL QuadraturePoint_Quadrangle1_(nipsx=nipsx, nipsy=nipsy, &
      quadType1=quadType1, quadType2=quadType2, refQuadrangle=refQuadrangle, &
        xij=xij, alpha1=alpha1, beta1=beta1, lambda1=lambda1, alpha2=alpha2, &
                  beta2=beta2, lambda2=lambda2, ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE QuadraturePoint_Quadrangle4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Quadrangle1_
! internal variables
REAL(DFP) :: x(4, nipsx(1)), y(2, nipsy(1)), areal
REAL(DFP) :: xi(2, nipsx(1) * nipsy(1))
INTEGER(I4B) :: ii, jj, nsd, np, nq
CHARACTER(len=1) :: astr

REAL(DFP), PARAMETER :: x12(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])

IF (PRESENT(xij)) THEN
  nsd = MAX(SIZE(xij, 1), 2)
ELSE
  nsd = 2
END IF

nrow = nsd + 1
ncol = nipsx(1) * nipsy(1)

CALL QuadraturePoint_Line_(nips=nipsx, quadType=quadType1, xij=x12, &
       layout="INCREASING", alpha=alpha1, beta=beta1, lambda=lambda1, ans=x, &
                           nrow=ii, ncol=np)

CALL QuadraturePoint_Line_(nips=nipsy, quadType=quadType2, xij=x12, &
       layout="INCREASING", alpha=alpha2, beta=beta2, lambda=lambda2, ans=y, &
                           nrow=ii, ncol=nq)

DO CONCURRENT(ii=1:np, jj=1:nq)
  ans(1, nq * (ii - 1) + jj) = x(1, ii)
  ans(2, nq * (ii - 1) + jj) = y(1, jj)
  ans(nrow, nq * (ii - 1) + jj) = x(2, ii) * y(2, jj)
END DO

! The mappings below write the points into ans, so they read a copy
xi(1:2, 1:ncol) = ans(1:2, 1:ncol)

IF (PRESENT(xij)) THEN
  ! The mapping overwrites the points, so scale the weights first
  CALL ScaleWeightsByJacobian(xij=xij, ans=ans(1:nrow, 1:ncol))

  CALL FromBiUnitQuadrangle2Quadrangle_(xin=xi, x1=xij(:, 1), &
          x2=xij(:, 2), x3=xij(:, 3), x4=xij(:, 4), ans=ans, nrow=ii, ncol=jj)

  RETURN
END IF

astr = UpperCase(refQuadrangle(1:1))
IF (astr .EQ. "U") THEN
  CALL FromBiUnitQuadrangle2UnitQuadrangle_(xin=xi, ans=ans, &
                                            nrow=ii, ncol=jj)

  areal = JacobianQuadrangle(from="BIUNIT", to="UNIT", xij=xij)

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

  RETURN
END IF

END PROCEDURE QuadraturePoint_Quadrangle1_

!----------------------------------------------------------------------------
!                                                    ScaleWeightsByJacobian
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Multiplies each weight by the Jacobian of the bilinear map.
!
! The map takes the biunit square to the quadrangle with vertices `xij`.
! The first two rows of `ans` hold the points in the biunit square.
! The last row holds the weights, which are changed.
!
! In 2D the sign is chosen such that the Jacobian is positive at the centre.
! So clockwise vertices give positive weights, and the weights always sum to
! the area.

PURE SUBROUTINE ScaleWeightsByJacobian(xij, ans)
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! vertices of the quadrangle, one per column
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points in the first two rows, weights in the last row

  REAL(DFP) :: a(3), b(3), c(3), dx1(3), dx2(3), normal(3), jac, orient
  INTEGER(I4B) :: ii, n, nrow
  LOGICAL(LGT) :: is2D

  nrow = SIZE(ans, 1)
  n = MIN(SIZE(xij, 1), 3)
  is2D = n .LE. 2

  ! x = x0 + a * xi + b * eta + c * xi * eta
  a = 0.0_DFP
  b = 0.0_DFP
  c = 0.0_DFP
  a(1:n) = 0.25_DFP * (xij(1:n, 2) + xij(1:n, 3) - xij(1:n, 1) - xij(1:n, 4))
  b(1:n) = 0.25_DFP * (xij(1:n, 3) + xij(1:n, 4) - xij(1:n, 1) - xij(1:n, 2))
  c(1:n) = 0.25_DFP * (xij(1:n, 1) + xij(1:n, 3) - xij(1:n, 2) - xij(1:n, 4))

  orient = SIGN(1.0_DFP, a(1) * b(2) - a(2) * b(1))

  DO ii = 1, SIZE(ans, 2)
    dx1 = a + c * ans(2, ii)
    dx2 = b + c * ans(1, ii)

    normal(1) = dx1(2) * dx2(3) - dx1(3) * dx2(2)
    normal(2) = dx1(3) * dx2(1) - dx1(1) * dx2(3)
    normal(3) = dx1(1) * dx2(2) - dx1(2) * dx2(1)

    IF (is2D) THEN
      jac = orient * normal(3)
    ELSE
      jac = NORM2(normal)
    END IF

    ans(nrow, ii) = ans(nrow, ii) * jac
  END DO

END SUBROUTINE ScaleWeightsByJacobian

END SUBMODULE QuadratureMethods
