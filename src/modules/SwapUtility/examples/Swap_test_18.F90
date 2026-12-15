!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Swap complex scalars, vectors and matrices with a mask

PROGRAM main
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: scalars
BLOCK
  COMPLEX(DFPC) :: a, b
  a = CMPLX(1.0_DFP, 2.0_DFP, DFPC)
  b = CMPLX(3.0_DFP, 4.0_DFP, DFPC)
  CALL Swap(a, b, .FALSE._LGT)
  CALL OK(a .EQ. CMPLX(1.0_DFP, 2.0_DFP, DFPC), "scalar: mask false")
  CALL Swap(a, b, .TRUE._LGT)
  CALL OK(a .EQ. CMPLX(3.0_DFP, 4.0_DFP, DFPC) .AND. &
          b .EQ. CMPLX(1.0_DFP, 2.0_DFP, DFPC), "scalar: mask true")
END BLOCK

! Test 2: vectors
BLOCK
  COMPLEX(DFPC) :: a(3), b(3), a0(3), b0(3)
  LOGICAL(LGT) :: mask(3)
  a0 = [(1.0_DFP, 0.0_DFP), (2.0_DFP, 0.0_DFP), (3.0_DFP, 0.0_DFP)]
  b0 = [(0.0_DFP, 1.0_DFP), (0.0_DFP, 2.0_DFP), (0.0_DFP, 3.0_DFP)]
  a = a0
  b = b0
  mask = [.TRUE., .FALSE., .TRUE.]
  CALL Swap(a, b, mask)
  CALL OK(ALL(MERGE(b0, a0, mask) .EQ. a), "vector: a")
  CALL OK(ALL(MERGE(a0, b0, mask) .EQ. b), "vector: b")
END BLOCK

! Test 3: matrices
BLOCK
  COMPLEX(DFPC) :: a(2, 2), b(2, 2), a0(2, 2), b0(2, 2)
  LOGICAL(LGT) :: mask(2, 2)
  a0 = RESHAPE([(1.0_DFP, 1.0_DFP), (2.0_DFP, 2.0_DFP), &
                (3.0_DFP, 3.0_DFP), (4.0_DFP, 4.0_DFP)], [2, 2])
  b0 = -a0
  a = a0
  b = b0
  mask = RESHAPE([.TRUE., .FALSE., .FALSE., .TRUE.], [2, 2])
  CALL Swap(a, b, mask)
  CALL OK(ALL(MERGE(b0, a0, mask) .EQ. a), "matrix: a")
  CALL OK(ALL(MERGE(a0, b0, mask) .EQ. b), "matrix: b")
END BLOCK

END PROGRAM main
