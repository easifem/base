!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Find the Cuthill-McKee ordering of a graph
!
! Description:
!   Small graphs have a known order: a line, a tree where the degree decides
!   the order, and a graph with several components. A node with many
!   neighbours checks the sorting by degree. For a nonsymmetric pattern, the
!   result must still be a permutation.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: GetCuthillMcKeeOrdering
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nmax = 100
INTEGER(I4B) :: ja(4 * nmax), ia(nmax + 1), riord(nmax), mask(nmax), &
                degree(nmax), ii, deg1, deg2
INTEGER(I4B), ALLOCATABLE :: edges(:, :)
LOGICAL(LGT) :: isok

! Test 1: a line, 3 - 1 - 5 - 2 - 4
CALL SetGraph(5, RESHAPE([3, 1, 1, 5, 5, 2, 2, 4], [2, 4]), .TRUE.)
CALL GetCuthillMcKeeOrdering(5, ja, ia, riord, mask, degree)
CALL OK(ALL(riord(1:5) .EQ. [3, 1, 5, 2, 4]), "line: order")
CALL OK(ALL(degree(1:5) .EQ. [2, 2, 1, 1, 2]), "line: degree")

! Test 2: a tree. Node 1 has the neighbours 2 (degree 3), 3 (degree 2),
! 4 and 5 (degree 1). The most distant nodes are 6, 7 and 8.
CALL SetGraph(8, RESHAPE([1, 2, 1, 3, 1, 4, 1, 5, 2, 6, 2, 7, 3, 8], &
                         [2, 7]), .TRUE.)
CALL GetCuthillMcKeeOrdering(8, ja, ia, riord, mask, degree)
CALL OK(ALL(riord(1:8) .EQ. [8, 3, 1, 4, 5, 2, 6, 7]), &
        "tree: neighbours by increasing degree")

! Test 3: the components 1 - 6 - 3, 2 and 4 - 5
CALL SetGraph(6, RESHAPE([1, 6, 6, 3, 4, 5], [2, 3]), .TRUE.)
CALL GetCuthillMcKeeOrdering(6, ja, ia, riord, mask, degree)
CALL OK(ALL(riord(1:6) .EQ. [3, 6, 1, 2, 5, 4]), &
        "components: one after the other")

! Test 4: node 1 is connected to all others. Some of them have an edge
ALLOCATE (edges(2, 2 * nmax))
edges(1, 1:nmax - 1) = 1
edges(2, 1:nmax - 1) = [(ii, ii=2, nmax)]
deg1 = nmax - 1
edgeLoop: DO ii = nmax - 1, 40, -1
  IF (MOD(ii, 3) .EQ. 0) CYCLE edgeLoop
  deg1 = deg1 + 1
  edges(:, deg1) = [ii, ii + 1]
END DO edgeLoop
CALL SetGraph(nmax, edges(:, 1:deg1), .TRUE.)
CALL GetCuthillMcKeeOrdering(nmax, ja, ia, riord, mask, degree)
isok = IsPermutation(riord) .AND. riord(2) .EQ. 1
DO ii = 4, nmax
  deg1 = degree(riord(ii - 1))
  deg2 = degree(riord(ii))
  isok = isok .AND. (deg1 .LT. deg2 .OR. &
                     (deg1 .EQ. deg2 .AND. riord(ii - 1) .LT. riord(ii)))
END DO
CALL OK(isok, "many neighbours: sorted by degree and number")
CALL OK(MAXVAL(degree(2:)) .EQ. 3 .AND. MINVAL(degree(2:)) .EQ. 1, &
        "many neighbours: different degrees")

! Test 5: a nonsymmetric pattern, only the edges from i to i + 1
CALL SetGraph(5, RESHAPE([1, 2, 2, 3, 3, 4, 4, 5], [2, 4]), .FALSE.)
CALL GetCuthillMcKeeOrdering(5, ja, ia, riord, mask, degree)
CALL OK(IsPermutation(riord(1:5)), "nonsymmetric: permutation")

! Test 6: one node without neighbours
ia(1:2) = [1, 2]
ja(1) = 1
CALL GetCuthillMcKeeOrdering(1, ja, ia, riord, mask, degree)
CALL OK(riord(1) .EQ. 1 .AND. degree(1) .EQ. 0, "one node")

CONTAINS

! CSR pattern of a graph with the given edges, and the diagonal
SUBROUTINE SetGraph(n, edge, isSymmetric)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B), INTENT(IN) :: edge(:, :)
  LOGICAL(LGT), INTENT(IN) :: isSymmetric

  INTEGER(I4B) :: irow, k, nnz

  nnz = 0
  ia(1) = 1
  DO irow = 1, n
    nnz = nnz + 1
    ja(nnz) = irow
    DO k = 1, SIZE(edge, 2)
      IF (edge(1, k) .EQ. irow) THEN
        nnz = nnz + 1
        ja(nnz) = edge(2, k)
      ELSE IF (isSymmetric .AND. edge(2, k) .EQ. irow) THEN
        nnz = nnz + 1
        ja(nnz) = edge(1, k)
      END IF
    END DO
    ia(irow + 1) = nnz + 1
  END DO
END SUBROUTINE SetGraph

! True if perm contains each of 1, ..., SIZE(perm) once
FUNCTION IsPermutation(perm) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: perm(:)
  LOGICAL(LGT) :: ans

  LOGICAL(LGT) :: seen(SIZE(perm))
  INTEGER(I4B) :: jj

  ans = .FALSE.
  seen = .FALSE.
  DO jj = 1, SIZE(perm)
    IF (perm(jj) .LT. 1 .OR. perm(jj) .GT. SIZE(perm)) RETURN
    IF (seen(perm(jj))) RETURN
    seen(perm(jj)) = .TRUE.
  END DO
  ans = .TRUE.
END FUNCTION IsPermutation

END PROGRAM main
