!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Flux matrix with different test and trial functions
!
! The trial functions are the bilinear functions of the unit square. The
! face is y = 0 with the outward normal n = (0, -1). Two Gauss points
! integrate the matrix exactly. The fluxes grad N.n of the trial functions
! on the face are g = [1-x, x, -x, -(1-x)].
!
! The test functions are 1, x, x^2 and 0 on the face. They differ from the
! trial functions, so the test sees a mix-up of the two arguments.
!
! - Test 1: k = 1 + x at the face points. With 1 and x as test functions,
!   M(1,:) = [2/3, 5/6, -5/6, -2/3], M(2,:) = [1/4, 7/12, -7/12, -1/4].
!   Row 4 is zero.
! - Test 2: constant k = 2. M(1,:) = [1, 1, -1, -1],
!   M(2,:) = [1/3, 2/3, -2/3, -1/3], M(3,:) = [1/6, 1/2, -1/2, -1/6].
! - Test 3: the method overwrites the old values of the 4 x 4 block, and
!   leaves the rest of ans alone.

PROGRAM main
USE BaseType, ONLY: ElemshapeData_
USE DiffusionNitscheMatrix_Method, ONLY: DiffusionNitscheMatrix1_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: old = 99.0_DFP
TYPE(ElemshapeData_) :: test, trial, facet
REAL(DFP) :: ans(6, 6), xq(2)
INTEGER(I4B) :: nrow, ncol

CALL MakeData(test, trial, facet, xq)

! Test 1: k = 1 + x at the face points
BLOCK
  REAL(DFP) :: ref(2, 4)

  ans = old
  CALL DiffusionNitscheMatrix1_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=1.0_DFP + xq, ans=ans, nrow=nrow, ncol=ncol)

  ref(1, :) = [8.0_DFP, 10.0_DFP, -10.0_DFP, -8.0_DFP] / 12.0_DFP
  ref(2, :) = [3.0_DFP, 7.0_DFP, -7.0_DFP, -3.0_DFP] / 12.0_DFP

  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "k(:): nrow and ncol")
  CALL OK(ALL(ABS(ans(1:2, 1:4) - ref) .LE. tol), &
          "k(:) = 1 + x: rows 1 and 2")
  CALL OK(ALL(ABS(ans(4, 1:4)) .LE. tol), &
          "k(:) = 1 + x: zero test function gives a zero row")
END BLOCK

! Test 2: constant k
BLOCK
  REAL(DFP) :: ref(4, 4)

  ans = old
  CALL DiffusionNitscheMatrix1_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=2.0_DFP, ans=ans, nrow=nrow, ncol=ncol)

  ref(1, :) = [6.0_DFP, 6.0_DFP, -6.0_DFP, -6.0_DFP] / 6.0_DFP
  ref(2, :) = [2.0_DFP, 4.0_DFP, -4.0_DFP, -2.0_DFP] / 6.0_DFP
  ref(3, :) = [1.0_DFP, 3.0_DFP, -3.0_DFP, -1.0_DFP] / 6.0_DFP
  ref(4, :) = 0.0_DFP

  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "constant k: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:4, 1:4) - ref) .LE. tol), &
          "constant k = 2: exact matrix")
END BLOCK

! Test 3: a second call overwrites the block and nothing else
BLOCK
  REAL(DFP) :: first(4, 4)

  first = ans(1:4, 1:4)
  CALL DiffusionNitscheMatrix1_( &
    testCellElemsd=test, trialCellElemsd=trial, facetElemsd=facet, &
    k=2.0_DFP, ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(ALL(ABS(ans(1:4, 1:4) - first) .LE. tol), &
          "a second call does not add to ans")
  CALL OK(ALL(ans(5:6, :) .EQ. old) .AND. ALL(ans(:, 5:6) .EQ. old), &
          "values outside nrow and ncol are not changed")
END BLOCK

CONTAINS

SUBROUTINE MakeData(testObj, trialObj, facetObj, x)
  TYPE(ElemshapeData_), INTENT(INOUT) :: testObj
  !! test functions, only the values
  TYPE(ElemshapeData_), INTENT(INOUT) :: trialObj
  !! trial functions, only the gradients
  TYPE(ElemshapeData_), INTENT(INOUT) :: facetObj
  !! face data
  REAL(DFP), INTENT(OUT) :: x(2)
  !! x coordinates of the quadrature points on the face

  INTEGER(I4B) :: ips

  x = 0.5_DFP + [-0.5_DFP, 0.5_DFP] / SQRT(3.0_DFP)

  testObj%nsd = 2
  testObj%nns = 4
  testObj%nips = 2
  ALLOCATE (testObj%N(4, 2))

  trialObj%nsd = 2
  trialObj%nns = 4
  trialObj%nips = 2
  ALLOCATE (trialObj%dNdXt(4, 2, 2))

  DO ips = 1, 2
    testObj%N(:, ips) = [1.0_DFP, x(ips), x(ips)**2, 0.0_DFP]
    ! dN/dx at (x, 0)
    trialObj%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP]
    ! dN/dy at (x, 0)
    trialObj%dNdXt(:, 2, ips) = [x(ips) - 1.0_DFP, -x(ips), x(ips), &
                                 1.0_DFP - x(ips)]
  END DO

  facetObj%nsd = 2
  facetObj%nips = 2
  facetObj%ws = [1.0_DFP, 1.0_DFP]
  facetObj%js = [0.5_DFP, 0.5_DFP]
  facetObj%thickness = [1.0_DFP, 1.0_DFP]
  facetObj%normal = RESHAPE([0.0_DFP, -1.0_DFP, 0.0_DFP, &
                             0.0_DFP, -1.0_DFP, 0.0_DFP], [3, 2])
END SUBROUTINE MakeData

END PROGRAM main
