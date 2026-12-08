!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing val(:) = objs(:) for a real array
!
! `val = objs` joins the values of all entries of `objs`, in order,
! into the allocatable real array `val`.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: two entries are joined in order
BLOCK
  TYPE(RealVector_) :: objs(2)
  REAL(DFP), ALLOCATABLE :: val(:)
  objs(1)%val = [1.0_DFP, 2.0_DFP]
  objs(2)%val = [3.0_DFP, 4.0_DFP, 5.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 5, "val = objs: size")
  CALL OK(ALL(ABS(val - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                         5.0_DFP]) .LT. tol), "val = objs: values")
END BLOCK

! Test 2: a larger val is shrunk to the total size of objs
BLOCK
  TYPE(RealVector_) :: objs(2)
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (val(10))
  val = 9.0_DFP
  objs(1)%val = [1.0_DFP]
  objs(2)%val = [2.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 2, "val = objs: larger val, size")
  CALL OK(ALL(ABS(val - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "val = objs: larger val, values")
END BLOCK

! Test 3: an entry with zero values is skipped
BLOCK
  TYPE(RealVector_) :: objs(3)
  REAL(DFP), ALLOCATABLE :: val(:)
  objs(1)%val = [1.0_DFP]
  ALLOCATE (objs(2)%val(0))
  objs(3)%val = [3.0_DFP, 4.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 3, "val = objs: zero-size entry, size")
  CALL OK(ALL(ABS(val - [1.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "val = objs: zero-size entry, values")
END BLOCK

END PROGRAM main
