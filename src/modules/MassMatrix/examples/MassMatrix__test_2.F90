!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: MassMatrix_ from shape function arrays
!
! These overloads take the shape function values N(I, ips), M(J, ips)
! and the quadrature data js, ws, thickness directly. The data is a
! linear line element on [0, 2] with a 2-point Gauss rule, so the mass
! matrix is m = 1/3 [2 1; 1 2].

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: N(2, 2), js(2), ws(2), thickness(2), mexact(2, 2), xi(2)
INTEGER(I4B) :: ips

xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
DO ips = 1, 2
  N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
  N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
END DO
js = 1.0_DFP
ws = 1.0_DFP
thickness = 1.0_DFP
mexact = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 3.0_DFP

! Test 1: mass matrix from arrays
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=thickness, nips=2, &
                   nns1=2, nns2=2, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "arrays: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:2, 1:2) - mexact) .LT. tol), "arrays: exact matrix")
END BLOCK

! Test 2: thickness scales the matrix
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=3.0_DFP * thickness, &
                   nips=2, nns1=2, nns2=2, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(ans - 3.0_DFP * mexact) .LT. tol), &
          "arrays: thickness 3 gives 3 m")
END BLOCK

! Test 3: skipVertices drops the first tVertices rows and columns
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=thickness, nips=2, &
                   nns1=2, nns2=2, skipVertices=.FALSE., tVertices=1, &
                   ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ALL(ABS(ans - mexact) .LT. tol), &
          "skipVertices false: full matrix")

  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=thickness, nips=2, &
                   nns1=2, nns2=2, skipVertices=.TRUE., tVertices=1, &
                   ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 1, "skipVertices: nrow, ncol = 1")
  CALL OK(ABS(ans(1, 1) - mexact(2, 2)) .LT. tol, &
          "skipVertices: entry of node 2")

  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=thickness, nips=2, &
                   nns1=2, nns2=2, skipVertices=.TRUE., tVertices=2, &
                   ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "skipVertices: nothing left gives nrow = ncol = 0")
END BLOCK

! Test 4: ans = ansCoeff * ans + scale * m
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = 1.0_DFP
  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=thickness, nips=2, &
                   nns1=2, nns2=2, ans=ans, nrow=nrow, ncol=ncol, &
                   ansCoeff=1.0_DFP, scale=2.0_DFP)
  CALL OK(ALL(ABS(ans - (1.0_DFP + 2.0_DFP * mexact)) .LT. tol), &
          "ansCoeff=1, scale=2: ans + 2 m")

  ans = 1.0_DFP
  CALL MassMatrix_(N=N, M=N, js=js, ws=ws, thickness=thickness, nips=2, &
                   nns1=2, nns2=2, ans=ans, nrow=nrow, ncol=ncol, &
                   ansCoeff=0.5_DFP, scale=2.0_DFP)
  CALL OK(ALL(ABS(ans - (0.5_DFP + 2.0_DFP * mexact)) .LT. tol), &
          "ansCoeff=0.5, scale=2: 0.5 ans + 2 m")
END BLOCK

END PROGRAM main
