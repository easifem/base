!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate, ReferencePrism and ReferencePrism_Pointer

PROGRAM main
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE ReferencePrism_Method, ONLY: Initiate
USE ReferencePrism_Method, ONLY: ReferencePrism
USE ReferencePrism_Method, ONLY: ReferencePrism_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: unitXij(3, 6)

unitXij = RESHAPE([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                   0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])

! Test 1: Initiate with defaults gives the unit prism metadata
BLOCK
  TYPE(ReferencePrism_) :: obj
  CALL Initiate(obj=obj, nsd=3)
  CALL OK(ALL(obj%entityCounts .EQ. [6, 9, 5, 1]), "entity counts")
  CALL OK(obj%name .EQ. Prism, "name is Prism")
  CALL OK(obj%xiDimension .EQ. 3, "xiDimension is 3")
  CALL OK(obj%order .EQ. 1, "order is 1")
  CALL OK(obj%nsd .EQ. 3, "nsd is 3")
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "default domain is UNIT")
  CALL OK(SIZE(obj%topology) .EQ. 21, "21 topology entries")
END BLOCK

! Test 2: default xij holds the unit prism vertices
BLOCK
  TYPE(ReferencePrism_) :: obj
  CALL Initiate(obj=obj, nsd=3)
  CALL OK(ALL(ABS(obj%xij - unitXij) .LT. tol), "unit prism vertices")
END BLOCK

! Test 3: point and edge topology
BLOCK
  TYPE(ReferencePrism_) :: obj
  CALL Initiate(obj=obj, nsd=3)
  CALL OK(obj%topology(6)%name .EQ. Point, "entry 6 is a point")
  CALL OK(SameNodes(obj%topology(6)%nptrs, [6]), "point 6 is node 6")
  CALL OK(obj%topology(7)%name .EQ. Line2, "entry 7 is a line")
  CALL OK(SameNodes(obj%topology(7)%nptrs, [1, 2]), &
          "edge 1 joins 1 and 2")
END BLOCK

! Test 4: face and cell topology
BLOCK
  TYPE(ReferencePrism_) :: obj
  INTEGER(I4B) :: jj
  CALL Initiate(obj=obj, nsd=3)
  jj = 6 + 9
  CALL OK(obj%topology(jj + 1)%name .EQ. Triangle3, "face 1 is Triangle3")
  CALL OK(SameNodes(obj%topology(jj + 1)%nptrs, [1, 3, 2]), &
          "face 1 nodes")
  CALL OK(obj%topology(jj + 2)%name .EQ. Quadrangle4, &
          "face 2 is Quadrangle4")
  CALL OK(SameNodes(obj%topology(jj + 2)%nptrs, [2, 3, 6, 5]), &
          "face 2 nodes")
  CALL OK(obj%topology(jj + 5)%name .EQ. Triangle3, "face 5 is Triangle3")
  CALL OK(SameNodes(obj%topology(jj + 5)%nptrs, [4, 5, 6]), &
          "face 5 nodes")
  CALL OK(obj%topology(21)%name .EQ. Prism, "entry 21 is the cell")
  CALL OK(SameNodes(obj%topology(21)%nptrs, [1, 2, 3, 4, 5, 6]), &
          "cell nodes")
END BLOCK

! Test 5: given xij is copied and the domain is GENERAL
BLOCK
  TYPE(ReferencePrism_) :: obj
  REAL(DFP) :: xij(3, 6)
  xij = 2.0_DFP * unitXij
  obj = ReferencePrism(nsd=3, xij=xij)
  CALL OK(ALL(ABS(obj%xij - xij) .LT. tol), "xij is copied")
  CALL OK(TRIM(obj%domainName) .EQ. "GENERAL", "scaled prism is GENERAL")
END BLOCK

! Test 6: pointer constructor
BLOCK
  CLASS(ReferencePrism_), POINTER :: obj
  obj => NULL()
  obj => ReferencePrism_Pointer(nsd=3)
  CALL OK(ASSOCIATED(obj), "pointer is associated")
  CALL OK(ALL(obj%entityCounts .EQ. [6, 9, 5, 1]), "pointer entity counts")
  DEALLOCATE (obj)
END BLOCK

CONTAINS

! Returns true if a and b have the same size and the same entries
PURE FUNCTION SameNodes(a, b) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: a(:)
  !! Node numbers to check
  INTEGER(I4B), INTENT(IN) :: b(:)
  !! Expected node numbers
  LOGICAL :: ans
  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(a .EQ. b)
END FUNCTION SameNodes

END PROGRAM main
