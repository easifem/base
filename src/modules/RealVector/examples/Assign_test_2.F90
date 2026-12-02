!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing obj = objs(:) for an array of RealVector_
!
! `obj = objs` joins the values of all entries of `objs`, in order,
! into `obj`. The total dimension of `obj` is set to 1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: SetTotalDimension
USE RealVector_Method, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: two entries are joined in order
BLOCK
  TYPE(RealVector_) :: obj, objs(2)
  objs(1)%val = [1.0_DFP, 2.0_DFP]
  objs(2)%val = [3.0_DFP, 4.0_DFP, 5.0_DFP]
  obj = objs
  CALL OK(SIZE(obj) .EQ. 5, "obj = objs: size")
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                             5.0_DFP]) .LT. tol), "obj = objs: values")
END BLOCK

! Test 2: a larger obj is shrunk to the total size of objs
BLOCK
  TYPE(RealVector_) :: obj, objs(2)
  obj%val = [9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP]
  objs(1)%val = [1.0_DFP]
  objs(2)%val = [2.0_DFP]
  obj = objs
  CALL OK(SIZE(obj) .EQ. 2, "obj = objs: larger obj, size")
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "obj = objs: larger obj, values")
END BLOCK

! Test 3: an entry with zero values is skipped
BLOCK
  TYPE(RealVector_) :: obj, objs(3)
  objs(1)%val = [1.0_DFP]
  ALLOCATE (objs(2)%val(0))
  objs(3)%val = [3.0_DFP, 4.0_DFP]
  obj = objs
  CALL OK(SIZE(obj) .EQ. 3, "obj = objs: zero-size entry, size")
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "obj = objs: zero-size entry, values")
END BLOCK

! Test 4: the total dimension of obj is set to 1
BLOCK
  TYPE(RealVector_) :: obj, objs(2)
  objs(1)%val = [1.0_DFP]
  objs(2)%val = [2.0_DFP]
  CALL SetTotalDimension(obj, 3_I4B)
  obj = objs
  CALL OK(GetTotalDimension(obj) .EQ. 1, "obj = objs: tDimension")
END BLOCK

! Test 5: a zero-size objs gives an empty obj
BLOCK
  TYPE(RealVector_) :: obj
  TYPE(RealVector_), ALLOCATABLE :: objs(:)
  ALLOCATE (objs(0))
  obj%val = [1.0_DFP, 2.0_DFP]
  obj = objs
  CALL OK(SIZE(obj) .EQ. 0, "obj = objs: zero-size objs, size")
END BLOCK

END PROGRAM main
