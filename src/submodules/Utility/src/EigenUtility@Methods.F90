! This program is mat part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR mat PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received mat copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(EigenUtility) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE MiscUtility, ONLY: Arth
USE MiscUtility, ONLY: ImaxLoc
USE MiscUtility, ONLY: Outerdiff
USE SwapUtility, ONLY: SWAP

#ifdef USE_LAPACK95
USE F95_Lapack, ONLY: SYEV
#else
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: stderr
#endif

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE SymEigenValues2by2
REAL(DFP) :: i1, i2, a, b
i1 = mat(1, 1) + mat(2, 2)
i2 = (mat(1, 1) - mat(2, 2))**2 + 4.0_DFP * (mat(1, 2)**2)
a = 0.5_DFP * i1
! b = SQRT(a**2 - i2)
b = 0.5_DFP * SQRT(i2)
ans(1) = a - b
ans(2) = a + b
END PROCEDURE SymEigenValues2by2

!----------------------------------------------------------------------------
!                                                                        Eye
!----------------------------------------------------------------------------

MODULE PROCEDURE SymEigenValues3by3
REAL(DFP) :: q, p, r, m12, m13, m23, scale, sinr, s(6), t(6)
REAL(DFP), PARAMETER :: twothirdpi = 2.0_DFP * math%pi / 3.0_DFP
REAL(DFP), PARAMETER :: sqrt2 = SQRT(2.0_DFP)
INTEGER(I4B) :: ii, jj

q = (mat(1, 1) + mat(2, 2) + mat(3, 3)) / 3.0_DFP

ans(1) = mat(1, 1) - q
ans(2) = mat(2, 2) - q
ans(3) = mat(3, 3) - q

scale = MAX(ABS(ans(1)), ABS(ans(2)), ABS(ans(3)), &
            ABS(mat(1, 2)), ABS(mat(1, 3)), ABS(mat(2, 3)))

! mat is a multiple of the identity
IF (scale .LE. 0.0_DFP) THEN
  ans = q
  RETURN
END IF

! Scale mat - q * I, so that p * p * p does not underflow or overflow.
ans = ans / scale
m12 = mat(1, 2) / scale
m13 = mat(1, 3) / scale
m23 = mat(2, 3) / scale

r = m12 * m12 + m13 * m13 + m23 * m23
p = SQRT((ans(1) * ans(1) + ans(2) * ans(2) + ans(3) * ans(3) + 2 * r) &
         / 6.0_DFP)

r = (ans(1) * (ans(2) * ans(3) - m23 * m23) &
     - m12 * (m12 * ans(3) - m23 * m13) &
     + m13 * (m12 * m23 - ans(2) * m13)) * 0.5_DFP

p = p * scale

! Now r is p**3 * COS(3 * phi). ACOS loses half of the digits when two
! eigenvalues are close, so compute p**3 * SIN(3 * phi) and use ATAN2.
! Let S be the scaled mat - q * I, and T the deviatoric part of S * S.
! The sine is SQRT((S:S) * (T:T) - (S:T)**2) / 6. The Lagrange identity
! turns the difference into a sum of squares, which has no cancellation.
s(1:3) = ans
s(4) = sqrt2 * m12
s(5) = sqrt2 * m13
s(6) = sqrt2 * m23

t(1) = ans(1) * ans(1) + m12 * m12 + m13 * m13
t(2) = ans(2) * ans(2) + m12 * m12 + m23 * m23
t(3) = ans(3) * ans(3) + m13 * m13 + m23 * m23
t(1:3) = t(1:3) - (t(1) + t(2) + t(3)) / 3.0_DFP
t(4) = sqrt2 * (m12 * (ans(1) + ans(2)) + m13 * m23)
t(5) = sqrt2 * (m13 * (ans(1) + ans(3)) + m12 * m23)
t(6) = sqrt2 * (m23 * (ans(2) + ans(3)) + m12 * m13)

sinr = 0.0_DFP
DO jj = 2, 6
  DO ii = 1, jj - 1
    sinr = sinr + (s(ii) * t(jj) - s(jj) * t(ii))**2
  END DO
END DO
sinr = SQRT(sinr) / 6.0_DFP

r = ATAN2(sinr, r) / 3.0_DFP

ans(3) = q + 2 * p * COS(r)
ans(1) = q + 2 * p * COS(r + twothirdpi)
ans(2) = 3 * q - ans(1) - ans(3)

! With repeated eigenvalues, round-off can break the increasing order.
ans(2) = MAX(ans(1), MIN(ans(2), ans(3)))

END PROCEDURE SymEigenValues3by3

!----------------------------------------------------------------------------
!                                                            SymEigenValues
!----------------------------------------------------------------------------

MODULE PROCEDURE SymEigenValuesUpto3
SELECT CASE (SIZE(mat, 1))
CASE (1)
  ans(1) = mat(1, 1)
CASE (2)
  ans = SymEigenValues2by2(mat=mat)
CASE (3)
  ans = SymEigenValues3by3(mat=mat)
CASE DEFAULT
  ERROR STOP "SymEigenValuesUpto3(): the size of mat should be 1, 2 or 3"
END SELECT
END PROCEDURE SymEigenValuesUpto3

!----------------------------------------------------------------------------
!                                                            SymEigenValues
!----------------------------------------------------------------------------

MODULE PROCEDURE SymEigenValues
INTEGER(I4B) :: n
#ifdef USE_LAPACK95
REAL(DFP), DIMENSION(SIZE(mat, 1), SIZE(mat, 2)) :: temp
#endif

n = SIZE(mat, 1)

SELECT CASE (n)
CASE (1)
  ans(1) = mat(1, 1)
CASE (2)
  ans = SymEigenValues2by2(mat=mat)
CASE (3)
  ans = SymEigenValues3by3(mat=mat)
CASE DEFAULT
#ifdef USE_LAPACK95
  temp = mat
  CALL SYEV(A=temp, W=ans, JOBZ="N")
#else
  CALL JacobiEigenValues(mat=mat, eigenValues=ans)
#endif
END SELECT
END PROCEDURE SymEigenValues

!----------------------------------------------------------------------------
!                                                          JacobiEigenValues
!----------------------------------------------------------------------------

#ifndef USE_LAPACK95

! Eigenvalues in increasing order by the Jacobi method. It replaces SYEV
! in a build without Lapack95.
SUBROUTINE JacobiEigenValues(mat, eigenValues)
  REAL(DFP), INTENT(IN) :: mat(:, :)
  !! symmetric matrix of shape (n, n)
  REAL(DFP), INTENT(OUT) :: eigenValues(:)
  !! eigenvalues in increasing order, size n

  INTEGER(I4B), PARAMETER :: maxIter = 50_I4B
  REAL(DFP) :: vec(SIZE(mat, 1), SIZE(mat, 2)), val(SIZE(mat, 1))
  INTEGER(I4B) :: n, info

  n = SIZE(mat, 1)
  CALL GetSymEigenJacobi(mat=mat, eigenValues=val, eigenVectors=vec, &
                         maxIter=maxIter, info=info)

  IF (info .NE. 0) THEN
    CALL ErrorMsg( &
      msg="The Jacobi method did not converge", &
      file=__FILE__, &
      line=__LINE__, &
      routine="JacobiEigenValues()", &
      unitno=stderr)
  END IF

  ! GetSymEigenJacobi returns the decreasing order
  eigenValues(1:n) = val(n:1:-1)
END SUBROUTINE JacobiEigenValues

#endif

!----------------------------------------------------------------------------
!                                                            SymEigenValues
!----------------------------------------------------------------------------

MODULE PROCEDURE GetSymEigenValues_
INTEGER(I4B) :: n
n = SIZE(mat, 1)
SELECT CASE (n)
CASE (1)
  eigenValues(1) = mat(1, 1)
CASE (2)
  eigenValues = SymEigenValues2by2(mat=mat)
CASE (3)
  eigenValues = SymEigenValues3by3(mat=mat)
CASE DEFAULT
#ifdef USE_LAPACK95
  CALL SYEV(A=mat, W=eigenValues, JOBZ="N")
#else
  CALL JacobiEigenValues(mat=mat, eigenValues=eigenValues)
#endif
END SELECT
END PROCEDURE GetSymEigenValues_

!----------------------------------------------------------------------------
!                                                             SymEigenValues
!----------------------------------------------------------------------------

MODULE PROCEDURE GetSymEigenValues
REAL(DFP), DIMENSION(SIZE(mat, 1), SIZE(mat, 2)) :: temp
temp = mat
CALL GetSymEigenValues_(mat=temp, eigenValues=eigenValues)
END PROCEDURE GetSymEigenValues

!----------------------------------------------------------------------------
!                                                         GetSymEigenJacobi
!----------------------------------------------------------------------------

MODULE PROCEDURE GetSymEigenJacobi
INTEGER(I4B) :: i, ip, iq, n, tRot
REAL(DFP) :: c, g, h, s, sm, t, tau, theta, tol, tresh
REAL(DFP), DIMENSION(SIZE(EigenValues)) :: b, z
REAL(DFP), DIMENSION(SIZE(mat, 1), SIZE(mat, 2)) :: tempMat

tempMat = mat

n = SIZE(mat, 1)

! Initialize v to the identity matrix.
CALL unit_matrix(EigenVectors(:, :))

! Initialize b and d to the diagonal of A
! This vector will accumulate terms of the
! form tapq as in eq. (11.1.14).
b(:) = get_diag(tempMat(:, :))
EigenValues(:) = b(:)
z(:) = 0.0_DFP
tRot = 0

! Convergence tolerance, relative to the size of the entries of mat.
! The lower triangle is not read.
sm = SUM(ABS(tempMat), mask=upper_triangle(n, n))
tol = EPSILON(1.0_DFP) * (SUM(ABS(b)) + 2.0_DFP * sm)

sweep_loop: DO i = 1, MaxIter

  ! SUM off-diagonal elements.
  sm = SUM(ABS(tempMat), mask=upper_triangle(n, n))
  IF (sm .LE. tol) EXIT sweep_loop

  ! The normal return, which relies on quadratic convergence
  ! to machine underflow.
  tresh = MERGE(0.2_DFP * sm / n**2, 0.0_DFP, i < 4)

  ! On the first three sweeps, we will rotate only IF tresh exceeded.
  DO ip = 1, n - 1
    DO iq = ip + 1, n
      g = 100.0_DFP * ABS(tempMat(ip, iq))
      ! After four sweeps, skip the rotation IF the off-diagonal
      ! element is small.
      IF ((i > 4) .AND. (ABS(EigenValues(ip)) + g .EQ. &
        & ABS(EigenValues(ip))) .AND. (ABS(EigenValues(iq)) &
        & + g .EQ. ABS(EigenValues(iq)))) THEN

        tempMat(ip, iq) = 0.0_DFP

      ELSE IF (ABS(tempMat(ip, iq)) .GT. tresh) THEN

        h = EigenValues(iq) - EigenValues(ip)

        IF (ABS(h) + g .EQ. ABS(h)) THEN
          t = tempMat(ip, iq) / h
        ELSE
          theta = 0.5_DFP * h / tempMat(ip, iq)
          t = 1.0_DFP / (ABS(theta) + SQRT(1.0_DFP + theta**2))
          IF (theta .LT. 0.0_DFP) t = -t
        END IF

        c = 1.0_DFP / SQRT(1 + t**2)
        s = t * c
        tau = s / (1.0_DFP + c)
        h = t * tempMat(ip, iq)
        z(ip) = z(ip) - h
        z(iq) = z(iq) + h
        EigenValues(ip) = EigenValues(ip) - h
        EigenValues(iq) = EigenValues(iq) + h
        tempMat(ip, iq) = 0.0_DFP

        CALL jrotate(tempMat(1:ip - 1, ip), tempMat(1:ip - 1, iq))
        ! Case of rotations 1 ≤ j < p.
        CALL jrotate(tempMat(ip, ip + 1:iq - 1), tempMat(ip + 1:iq - 1, iq))
        ! Case of rotations p < j < q.
        CALL jrotate(tempMat(ip, iq + 1:n), tempMat(iq, iq + 1:n))
        ! Case of rotations q < j ≤ n.
        CALL jrotate(EigenVectors(:, ip), EigenVectors(:, iq))
        tRot = tRot + 1
      END IF
    END DO
  END DO

  b(:) = b(:) + z(:)
  ! Update d with the SUM of tapq, and reinitialize z.
  EigenValues(:) = b(:)
  z(:) = 0.0_DFP
END DO sweep_loop

! Sort the Eigen vector and Eigen values in decreasing order
CALL SortEigenValues(EigenValues=EigenValues, EigenVectors=EigenVectors)

IF (PRESENT(info)) THEN
  ! The last sweep can also give convergence, so sm is computed again.
  sm = SUM(ABS(tempMat), mask=upper_triangle(n, n))
  info = 1_I4B
  IF (sm .LE. tol) info = 0_I4B
END IF

CONTAINS

PURE SUBROUTINE jrotate(a1, a2)
  REAL(DFP), DIMENSION(:), INTENT(INOUT) :: a1, a2
  REAL(DFP), DIMENSION(SIZE(a1)) :: wk1
  wk1(:) = a1(:)
  a1(:) = a1(:) - s * (a2(:) + a1(:) * tau)
  a2(:) = a2(:) + s * (wk1(:) - a2(:) * tau)
END SUBROUTINE jrotate

PURE FUNCTION get_diag(mat) RESULT(ans)
  REAL(DFP), DIMENSION(:, :), INTENT(IN) :: mat
  REAL(DFP), DIMENSION(SIZE(mat, 1)) :: ans
  INTEGER(I4B) :: j
  j = SIZE(mat, 1)
  DO j = 1, SIZE(mat, 1)
    ans(j) = mat(j, j)
  END DO
END FUNCTION get_diag

PURE SUBROUTINE unit_matrix(mat)
  REAL(DFP), DIMENSION(:, :), INTENT(OUT) :: mat
  INTEGER(I4B) :: my_i, my_n
  my_n = MIN(SIZE(mat, 1), SIZE(mat, 2))
  mat(:, :) = 0.0_DFP
  DO my_i = 1, my_n
    mat(my_i, my_i) = 1.0_DFP
  END DO
END SUBROUTINE unit_matrix

PURE SUBROUTINE SortEigenValues(EigenValues, EigenVectors)
  REAL(DFP), DIMENSION(:), INTENT(INOUT) :: EigenValues
  REAL(DFP), DIMENSION(:, :), INTENT(INOUT) :: EigenVectors
  INTEGER(I4B) :: my_i, j, my_n

  my_n = SIZE(EigenValues)

  DO my_i = 1, my_n - 1
    j = ImaxLoc(EigenValues(my_i:my_n))
    j = j + my_i - 1
    IF (j .NE. my_i) THEN
      CALL SWAP(EigenValues(my_i), EigenValues(j))
      CALL SWAP(EigenVectors(:, my_i), EigenVectors(:, j))
    END IF
  END DO
END SUBROUTINE SortEigenValues

PURE FUNCTION upper_triangle(j, k, extra) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: j, k
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: extra
  LOGICAL(LGT), DIMENSION(j, k) :: ans
  INTEGER(I4B) :: my_n
  my_n = 0
  IF (PRESENT(extra)) my_n = extra
  ans = (OuterDiff(Arth(1, 1, j), Arth(1, 1, k)) < my_n)
END FUNCTION upper_triangle

! PURE FUNCTION lower_triangle(j,k,extra)
!   INTEGER(I4B), INTENT(IN) :: j,k
!   INTEGER(I4B), OPTIONAL, INTENT(IN) :: extra
!   LOGICAL(LGT), DIMENSION(j,k) :: lower_triangle
!   INTEGER(I4B) :: n
!   n=0
!   IF (PRESENT(extra)) n=extra
!   lower_triangle=(outerdIFf(arth_i(1,1,j),arth_i(1,1,k)) > -n)
! END FUNCTION lower_triangle
END PROCEDURE GetSymEigenJacobi

END SUBMODULE Methods
