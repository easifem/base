!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Reallocate edge cases, size zero and a long shape vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: size zero, the array is not allocated
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:), m(:, :, :, :)

  CALL Reallocate(a, 0_I4B)
  CALL OK(ALLOCATED(a), "rank 1: allocated with size 0")
  CALL OK(SIZE(a) .EQ. 0_I4B, "rank 1: size is 0")

  CALL Reallocate(m, 2_I4B, 0_I4B, 3_I4B, 1_I4B)
  CALL OK(ALL(SHAPE(m) .EQ. [2_I4B, 0_I4B, 3_I4B, 1_I4B]), &
          "rank 4: shape with a zero extent")
END BLOCK

! Test 2: size zero with isExpand keeps the array and its values
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:), m(:, :)

  ALLOCATE (a(3), m(2, 2))
  a = 1_I4B
  m = 1_I4B
  CALL Reallocate(a, 0_I4B, isExpand=.TRUE.)
  CALL OK(SIZE(a) .EQ. 3_I4B, "rank 1: size is kept")
  CALL OK(ALL(a .EQ. 1_I4B), "rank 1: values are kept")

  CALL Reallocate(m, 0_I4B, 2_I4B, isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(m) .EQ. 2_I4B), "rank 2: shape is kept")
  CALL OK(ALL(m .EQ. 1_I4B), "rank 2: values are kept")
END BLOCK

! Test 3: growing from size zero
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:)

  CALL Reallocate(a, 0_I4B)
  CALL Reallocate(a, 2_I4B, isExpand=.TRUE., expandFactor=2_I4B)
  CALL OK(SIZE(a) .EQ. 4_I4B, "grows from 0 to 2 * 2")
  CALL OK(ALL(a .EQ. 0.0_DFP), "new vector is zero")
END BLOCK

! Test 4: only the first entries of a long shape vector are used
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:), m(:, :), c(:, :, :)
  INTEGER(I4B) :: s(4)

  s = [2_I4B, 3_I4B, 4_I4B, 9_I4B]
  CALL Reallocate(a, s)
  CALL OK(SIZE(a) .EQ. 2_I4B, "rank 1 uses s(1)")
  CALL Reallocate(m, s)
  CALL OK(ALL(SHAPE(m) .EQ. s(1:2)), "rank 2 uses s(1:2)")
  CALL Reallocate(c, s)
  CALL OK(ALL(SHAPE(c) .EQ. s(1:3)), "rank 3 uses s(1:3)")
END BLOCK

! Test 5: the s form passes isExpand and expandFactor
BLOCK
  REAL(DFP), ALLOCATABLE :: m(:, :)

  CALL Reallocate(m, [2_I4B, 4_I4B])
  CALL Reallocate(m, [3_I4B, 1_I4B], isExpand=.TRUE., &
                  expandFactor=2_I4B)
  CALL OK(ALL(SHAPE(m) .EQ. [6_I4B, 4_I4B]), "s form: shape is (6, 4)")
  CALL OK(ALL(m .EQ. 0.0_DFP), "s form: new array is zero")
END BLOCK

! Test 6: expandFactor without isExpand is not used
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:), m(:, :)

  CALL Reallocate(a, 2_I4B)
  CALL Reallocate(a, 3_I4B, expandFactor=4_I4B)
  CALL OK(SIZE(a) .EQ. 3_I4B, "rank 1: size is 3")
  CALL Reallocate(m, 2_I4B, 2_I4B)
  CALL Reallocate(m, 3_I4B, 2_I4B, expandFactor=4_I4B)
  CALL OK(ALL(SHAPE(m) .EQ. [3_I4B, 2_I4B]), "rank 2: shape is (3, 2)")
END BLOCK

! Test 7: logical vector grows with the row form
BLOCK
  LOGICAL(LGT), ALLOCATABLE :: a(:)

  CALL Reallocate(a, 2_I4B)
  a = .TRUE.
  CALL Reallocate(a, 3_I4B, isExpand=.TRUE., expandFactor=2_I4B)
  CALL OK(SIZE(a) .EQ. 6_I4B, "logical: size is 3 * 2")
  CALL OK(.NOT. ANY(a), "logical: new vector is .FALSE.")
END BLOCK

END PROGRAM main
