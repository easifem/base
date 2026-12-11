!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Default scale with separate space and time data
!
! The elements are the same as in STForceVector_test_7. Without a
! coefficient, ans(I, a) = 1/2 for all I and a. With the coefficient
! c(ips, ipt) = 2, ans(I, a) = 1.
!
! No call passes `scale`. The tests check that the default scale is 1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STForceVector_Method, ONLY: STForceVector_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: es, et

CALL MakeSpaceTime(es, et)

! Test 1: no coefficient
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVector_(testSpace=es, testTime=et, ans=ans, nrow=nrow, &
                      ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "no coefficient: nrow, ncol")
  CALL OK(ALL(ABS(ans - 0.5_DFP) .LT. tol), &
          "no coefficient: default scale")
END BLOCK

! Test 2: no coefficient, with addContribution
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = 1.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, ans=ans, nrow=nrow, &
                      ncol=ncol, addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans - 1.5_DFP) .LT. tol), &
          "no coefficient: default scale, addContribution")
END BLOCK

! Test 3: c at the quadrature points
BLOCK
  REAL(DFP) :: ans(2, 2), cq(2, 2)
  INTEGER(I4B) :: nrow, ncol
  cq = 2.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, c=cq, ans=ans, &
                      nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, &
          "c at quadrature points: nrow, ncol")
  CALL OK(ALL(ABS(ans - 1.0_DFP) .LT. tol), &
          "c at quadrature points: default scale")
END BLOCK

! Test 4: c at the quadrature points, with addContribution
BLOCK
  REAL(DFP) :: ans(2, 2), cq(2, 2)
  INTEGER(I4B) :: nrow, ncol
  cq = 2.0_DFP
  ans = 1.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, c=cq, ans=ans, &
                      nrow=nrow, ncol=ncol, addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans - 2.0_DFP) .LT. tol), &
          "c at quadrature points: default scale, addContribution")
END BLOCK

CONTAINS

!> Linear space element on [-1, 1] and linear time element on [0, 1],
! each with two Gauss points
SUBROUTINE MakeSpaceTime(space, time)
  TYPE(ElemShapeData_), INTENT(INOUT) :: space
  !! shape data in space
  TYPE(ElemShapeData_), INTENT(INOUT) :: time
  !! shape data in time
  REAL(DFP) :: xi(2), nmat(2, 2)

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)

  space%nsd = 1
  space%xidim = 1
  space%nns = 2
  space%nips = 2
  space%N = nmat
  space%ws = [1.0_DFP, 1.0_DFP]
  space%js = [1.0_DFP, 1.0_DFP]
  space%thickness = [1.0_DFP, 1.0_DFP]

  time%nsd = 1
  time%xidim = 1
  time%nns = 2
  time%nips = 2
  time%N = nmat
  time%ws = [1.0_DFP, 1.0_DFP]
  time%js = [0.5_DFP, 0.5_DFP]
  time%thickness = [1.0_DFP, 1.0_DFP]
END SUBROUTINE MakeSpaceTime

END PROGRAM main
