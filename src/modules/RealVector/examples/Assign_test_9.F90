!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that obj1 = obj2 copies the total dimension
!
! `obj1 = obj2` gives `obj1` the total dimension of `obj2`.
! `obj = objs(:)` joins the entries, so it sets the total dimension
! of `obj` to 1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: SetTotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: obj1 = obj2 copies the total dimension of obj2
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj2%val = [1.0_DFP, 2.0_DFP]
  CALL SetTotalDimension(obj2, 3_I4B)
  obj1 = obj2
  CALL OK(GetTotalDimension(obj1) .EQ. 3, "obj1 = obj2: tDimension 3")
  CALL OK(ALL(obj1%val .EQ. [1.0_DFP, 2.0_DFP]), "obj1 = obj2: values")
END BLOCK

! Test 2: obj1 with total dimension 2 takes 1 from obj2
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj2%val = [1.0_DFP]
  CALL SetTotalDimension(obj1, 2_I4B)
  obj1 = obj2
  CALL OK(GetTotalDimension(obj1) .EQ. 1, "obj1 = obj2: tDimension 1")
END BLOCK

! Test 3: obj = objs(:) sets the total dimension to 1
BLOCK
  TYPE(RealVector_) :: obj, objs(2)
  objs(1)%val = [1.0_DFP]
  objs(2)%val = [2.0_DFP]
  CALL SetTotalDimension(objs(1), 3_I4B)
  CALL SetTotalDimension(objs(2), 3_I4B)
  obj = objs
  CALL OK(GetTotalDimension(obj) .EQ. 1, "obj = objs: tDimension 1")
END BLOCK

END PROGRAM main
