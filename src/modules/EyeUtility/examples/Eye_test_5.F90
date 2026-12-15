!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the shape, kind and sizes of the result of Eye

PROGRAM main
USE EyeUtility, ONLY: Eye
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: shape of the function result
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4

  CALL OK(ALL(SHAPE(Eye(n, 1_I4B)) .EQ. [n, n]), "Eye(m, I4B) shape")
  CALL OK(ALL(SHAPE(Eye(n, 1.0_DFP)) .EQ. [n, n]), "Eye(m, DFP) shape")
  CALL OK(ALL(SHAPE(Eye(n)) .EQ. [n, n]), "Eye(m) shape")
END BLOCK

! Test 2: kind of the function result
BLOCK
  CALL OK(KIND(Eye(2_I4B, 1_I4B)) .EQ. I4B, "Eye(m, I4B) kind")
  CALL OK(KIND(Eye(2_I4B, 1.0_DFP)) .EQ. DFP, "Eye(m, DFP) kind")
  CALL OK(KIND(Eye(2_I4B)) .EQ. DFP, "Eye(m) kind")
END BLOCK

! Test 3: the value of an integer DataType is ignored
BLOCK
  INTEGER(I4B) :: a(3, 3), b(3, 3)

  a = Eye(3_I4B, 1_I4B)
  b = Eye(3_I4B, -7_I4B)
  CALL OK(ALL(a .EQ. b), "value of integer DataType is ignored")
END BLOCK

! Test 4: keyword arguments
BLOCK
  INTEGER(I4B) :: a(2, 2)
  REAL(DFP) :: b(2, 2)

  a = Eye(DataType=1_I4B, m=2_I4B)
  CALL OK(ALL(a .EQ. RESHAPE([1, 0, 0, 1], [2, 2])), &
          "keyword arguments, integer")

  b = Eye(DataType=1.0_DFP, m=2_I4B)
  CALL OK(ALL(b .EQ. Eye(m=2_I4B)), "keyword arguments, real")
END BLOCK

! Test 5: allocatable result and a size known only at run time
BLOCK
  INTEGER(I4B) :: n, ii
  INTEGER(I4B), ALLOCATABLE :: a(:, :)
  REAL(DFP), ALLOCATABLE :: b(:, :)
  LOGICAL :: isok

  isok = .TRUE.
  DO n = 1, 10
    a = Eye(n, 1_I4B)
    b = Eye(n)
    isok = isok .AND. ALL(SHAPE(a) .EQ. [n, n])
    isok = isok .AND. ALL(SHAPE(b) .EQ. [n, n])
    isok = isok .AND. COUNT(a .NE. 0_I4B) .EQ. n
    isok = isok .AND. COUNT(ABS(b) .GT. 0.0_DFP) .EQ. n
    DO ii = 1, n
      isok = isok .AND. a(ii, ii) .EQ. 1_I4B
      isok = isok .AND. ABS(b(ii, ii) - 1.0_DFP) .LE. 0.0_DFP
    END DO
  END DO
  CALL OK(isok, "allocatable results of sizes 1 to 10")
END BLOCK

! Test 6: sizes zero and negative give an empty matrix
BLOCK
  INTEGER(I4B) :: n

  n = 0
  CALL OK(SIZE(Eye(n, 1_I4B)) .EQ. 0, "size 0, integer")
  CALL OK(SIZE(Eye(n)) .EQ. 0, "size 0, real")

  n = -2
  CALL OK(ALL(SHAPE(Eye(n, 1_I4B)) .EQ. 0), "negative size, integer")
  CALL OK(ALL(SHAPE(Eye(n)) .EQ. 0), "negative size, real")
END BLOCK

END PROGRAM main
