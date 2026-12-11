!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: IsSurface knows the 2D elements of any order
!
! Description:
!   IsSurface is true for every type with xi dimension 2. IsVolume is
!   true for every type with xi dimension 3.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Triangle28
USE ReferenceElement_Method, ONLY: IsSurface
USE ReferenceElement_Method, ONLY: IsVolume
USE ReferenceElement_Method, ONLY: XiDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: high order surface elements
CALL OK(IsSurface(Triangle28), "Triangle28")
CALL OK(IsSurface(Quadrangle25), "Quadrangle25")

! Test 2: IsSurface and IsVolume agree with XiDimension
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok, isok2
  isok = .TRUE.
  isok2 = .TRUE.
  DO ii = -1, 150
    isok = isok .AND. (IsSurface(ii) .EQV. XiDimension(ii) .EQ. 2)
    isok2 = isok2 .AND. (IsVolume(ii) .EQV. XiDimension(ii) .EQ. 3)
  END DO
  CALL OK(isok, "IsSurface agrees with XiDimension")
  CALL OK(isok2, "IsVolume agrees with XiDimension")
END BLOCK

END PROGRAM main
