!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Copy ElemShapeData_ into STElemShapeData_ keeps the time data

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: STElemShapeData_
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: ASSIGNMENT(=)
USE ElemShapeData_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: tval(3) = [0.2_DFP, 0.3_DFP, 0.5_DFP]
REAL(DFP), PARAMETER :: dtval(3) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(ElemShapeData_) :: src

CALL ALLOCATE (src, nsd=2, xidim=2, nns=4, nips=5)
CALL RANDOM_NUMBER(src%N)

! Test 1: Initiate
BLOCK
  TYPE(STElemShapeData_) :: obj

  CALL SetTime(obj)
  CALL Initiate(obj, src)
  CALL Check(obj, "Initiate")
END BLOCK

! Test 2: assignment
BLOCK
  TYPE(STElemShapeData_) :: obj

  CALL SetTime(obj)
  obj = src
  CALL Check(obj, "assignment")
END BLOCK

CONTAINS

! Allocates obj with other space sizes and sets its time data
SUBROUTINE SetTime(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj
  !! space-time shape data

  CALL ALLOCATE (obj, nsd=1, xidim=1, nns=2, nips=2, nnt=3)
  obj%T = tval
  obj%dTdTheta = dtval
  obj%wt = 0.25_DFP
  obj%jt = 0.75_DFP
END SUBROUTINE SetTime

! The space data comes from src, the time data does not change
SUBROUTINE Check(obj, msg)
  TYPE(STElemShapeData_), INTENT(IN) :: obj
  !! copy of src
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check

  CALL OK(obj%nns .EQ. 4 .AND. obj%nips .EQ. 5, msg//": nns, nips")
  CALL OK(ALL(SHAPE(obj%N) .EQ. [4, 5]), msg//": shape of N")
  CALL OK(ALL(ABS(obj%N - src%N) .LT. tol), msg//": N")
  CALL OK(obj%nnt .EQ. 3, msg//": nnt")
  CALL OK(SIZE(obj%T) .EQ. 3, msg//": size of T")
  IF (SIZE(obj%T) .EQ. 3) THEN
    CALL OK(ALL(ABS(obj%T - tval) .LT. tol), msg//": T")
    CALL OK(ALL(ABS(obj%dTdTheta - dtval) .LT. tol), msg//": dTdTheta")
  END IF
  CALL OK(ABS(obj%wt - 0.25_DFP) .LT. tol .AND. &
          ABS(obj%jt - 0.75_DFP) .LT. tol, msg//": wt, jt")
END SUBROUTINE Check

END PROGRAM main
