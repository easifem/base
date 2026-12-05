!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing the face types of the prism and the pyramid
!
! The tables `faceElemTypePrism` and `faceElemTypePyramid` of
! `TypeRefelemOpt` follow the face order of the library.

PROGRAM main
USE BaseType, ONLY: elem => TypeElemNameOpt
USE BaseType, ONLY: opt => TypeRefelemOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: faces of a prism
BLOCK
  INTEGER(I4B) :: found(5), want(5)
  found = opt%faceElemTypePrism
  want = [elem%triangle, elem%quadrangle, elem%quadrangle, &
          elem%quadrangle, elem%triangle]
  CALL OK(ALL(found .EQ. want), "faces of prism")
END BLOCK

! Test 2: faces of a pyramid
BLOCK
  INTEGER(I4B) :: found(5), want(5)
  found = opt%faceElemTypePyramid
  want = [elem%quadrangle, elem%triangle, elem%triangle, &
          elem%triangle, elem%triangle]
  CALL OK(ALL(found .EQ. want), "faces of pyramid")
END BLOCK

END PROGRAM main
