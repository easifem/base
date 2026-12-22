! (c) Matthew Kennel, Institute for Nonlinear Science (2004)
!
! Licensed under the Academic Free License version 1.1 found in file LICENSE
! with additional provisions found in that same file.
!
! Changed for EASIFEM since April 2024: kinds, names, bug fixes and docs.

!> author: Matthew Kennel
! date: 2024-04-10
! summary: K-D tree to find the points near a point
!
! A K-D tree finds the points of a set that are near a query point. It is
! much faster than a search over all points. Only the Euclidean distance
! is supported.
!
! Typical use:
!
! 1. Build a tree with [[Kdtree2_create]].
! 2. Search with [[Kdtree2_n_nearest]] (the nearest `nn` points) or
!    [[Kdtree2_r_nearest]] (all points in a ball).
! 3. Free the tree with [[Kdtree2_Destroy]] and `DEALLOCATE`.
!
! The coordinates have the shape `(d, n)`: one point per column. All
! distances are **squared** distances, in the arguments and the results.
!
! @warning
! A search keeps its state in a module variable. So only one search can run
! at a time. Do not search from several threads at once.
! @endwarning
!
! Changes:
!   - 2026-12-22: Trees of many equal points no longer crash.
!   - 2026-12-22: Fixes for `dim`, for too little storage, for more results
!     than points, and for a second `Kdtree2_Destroy`.
!
! Reference: M. B. Kennel, KDTREE 2, 2004, `arXiv:physics/0408067`.

MODULE Kdtree2_Module
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: kdkind => DFP
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
USE InputUtility, ONLY: Input
USE Kd2PQueue_Module, ONLY: Kdtree2Result_
USE Kd2PQueue_Module, ONLY: pq
USE Kd2PQueue_Module, ONLY: pq_create
USE Kd2PQueue_Module, ONLY: pq_insert
USE Kd2PQueue_Module, ONLY: pq_replace_max
IMPLICIT NONE
PRIVATE

PUBLIC :: Kdtree2_
PUBLIC :: Kdtree2_create
PUBLIC :: Kdtree2_Destroy
PUBLIC :: Kdtree2_n_nearest
PUBLIC :: Kdtree2_n_nearest_around_point
PUBLIC :: Kdtree2_n_nearest_brute_force
PUBLIC :: Kdtree2_r_count
PUBLIC :: Kdtree2_r_count_around_point
PUBLIC :: Kdtree2_r_nearest
PUBLIC :: Kdtree2_r_nearest_around_point
PUBLIC :: Kdtree2_r_nearest_brute_force
PUBLIC :: Kdtree2_sort_results
PUBLIC :: Kdtree2Node_
PUBLIC :: Kdtree2Result_

INTEGER, PARAMETER :: bucket_size = 12
! The maximum number of points to keep in a terminal node.

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE interval
  REAL(kdkind) :: lower, upper
END TYPE interval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! an internal tree node
TYPE :: Kdtree2Node_
  PRIVATE
  INTEGER :: cut_dim
  ! the dimension to cut
  REAL(kdkind) :: cut_val
  ! where to cut the dimension
  REAL(kdkind) :: cut_val_left, cut_val_right
  ! improved cutoffs knowing the spread in child boxes.
  INTEGER :: l, u
  TYPE(Kdtree2Node_), POINTER :: left, right
  TYPE(interval), ALLOCATABLE :: box(:)
  ! child pointers
  ! Points included in this node are indexes[k] with k \in [l,u]
END TYPE Kdtree2Node_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: K-D tree of a set of points
!
! Build it with [[Kdtree2_create]] and free it with [[Kdtree2_Destroy]].

TYPE :: Kdtree2_
  INTEGER :: dimen = 0
  !! number of coordinates that the searches use
  INTEGER :: n = 0
  !! number of points
  LOGICAL :: sort = .FALSE.
  !! true if the searches sort the results by distance
  LOGICAL :: rearrange = .FALSE.
  !! true if the tree has its own copy of the data, `rearranged_data`
  REAL(kdkind), POINTER :: the_data(:, :) => NULL()
  !! points to the coordinates that the user gave
  !
  !  IMPORTANT NOTE:  IT IS DIMENSIONED   the_data(1:d,1:N)
  !  which may be opposite of what may be conventional.
  !  This is, because in Fortran, the memory layout is such that
  !  the first dimension is in sequential order.  Hence, with
  !  (1:d,1:N), all components of the vector will be in consecutive
  !  memory locations.  The search time is dominated by the
  !  evaluation of distances in the terminal nodes.  Putting all
  !  vector components in consecutive memory location improves
  !  memory cache locality, and hence search speed, and may enable
  !  vectorization on some processors and compilers.

  INTEGER, ALLOCATABLE :: ind(:)
  !! order of the points in the tree
  ! permuted index into the data, so that indexes[l..u] of some
  ! bucket represent the indexes of the actual points in that
  ! bucket.
  REAL(kdkind), ALLOCATABLE :: rearranged_data(:, :)
  !! copy of the coordinates in the order of the tree
  ! if (rearrange .eqv. .true.) then rearranged_data has been
  ! created so that rearranged_data(:,i) = the_data(:,ind(i)),
  ! permitting search to use more cache-friendly rearranged_data, at
  ! some initial computation and storage cost.
  TYPE(Kdtree2Node_), POINTER :: root => NULL()
  !! first node of the tree
END TYPE Kdtree2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! One of these is created for each search.
!
! Many fields are copied from the tree structure, in order to
! speed up the search.
!
TYPE :: tree_search_record
  PRIVATE
  INTEGER :: dimen
  INTEGER :: nn, nfound
  REAL(kdkind) :: ballsize
  INTEGER :: centeridx = 999, correltime = 9999
  ! exclude points within 'correltime' of 'centeridx', iff centeridx >= 0
  INTEGER :: nalloc ! how much allocated for results(:)?
  LOGICAL :: rearrange ! are the data rearranged or original?
  ! did the # of points found overflow the storage provided?
  LOGICAL :: overflow
  REAL(kdkind), POINTER :: qv(:) ! query vector
  TYPE(Kdtree2Result_), POINTER :: results(:) ! results
  TYPE(pq) :: pq
  REAL(kdkind), POINTER :: DATA(:, :) ! temp pointer to data
  INTEGER, POINTER :: ind(:) ! temp pointer to indexes
END TYPE tree_search_record

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE(tree_search_record), SAVE, TARGET :: sr ! A GLOBAL VARIABLE for search

CONTAINS

!----------------------------------------------------------------------------
!                                                              Kdtree2_create
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Builds a tree from a set of points
!
! Returns a pointer to a new tree of the points `input_data`. Free it with
! [[Kdtree2_Destroy]] and then `DEALLOCATE`.
!
! @warning
! The tree keeps a pointer to `input_data`, not a copy. The actual argument
! must have the `TARGET` attribute, and must exist as long as the tree.
! The only exception is a tree with `rearrange = .TRUE.` that is used with
! [[Kdtree2_n_nearest]], [[Kdtree2_r_nearest]] and [[Kdtree2_r_count]].
! These use the copy in the tree.
! @endwarning
!
! @note
! In a Debug build, the routine stops the program if there are fewer points
! than coordinates. In this case, `input_data` probably has the wrong
! shape.
! @endnote
!
! Changes:
!   - 2026-12-22: Many equal points no longer cause an endless recursion.
!   - 2026-12-22: `dim` can be less than `SIZE(input_data, 1)` together
!     with `rearrange = .TRUE.`.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_create_test_1.F90)
!
! See also: [[Kdtree2_Destroy]], [[Kdtree2_n_nearest]], [[Kdtree2_r_nearest]]

FUNCTION Kdtree2_create(input_data, dim, sort, rearrange) RESULT(mr)
  REAL(kdkind), TARGET, INTENT(IN) :: input_data(:, :)
  !! coordinates of the points, one point per column
  INTEGER, INTENT(IN), OPTIONAL :: dim
  !! number of coordinates that the searches use, from the first one
  !! Default is `SIZE(input_data, 1)`.
  LOGICAL, INTENT(IN), OPTIONAL :: sort
  !! true to sort the results of each search by distance
  !! Default is `.FALSE.`, which is faster.
  LOGICAL, INTENT(IN), OPTIONAL :: rearrange
  !! true to keep a copy of the data in the order of the tree
  !! It makes the searches faster, but needs more memory.
  !! Default is `.TRUE.`.
  TYPE(Kdtree2_), POINTER :: mr
  !! the new tree

  ! internal variables
  INTEGER :: i

  ALLOCATE (mr)
  mr%the_data => input_data
  ! pointer assignment

  mr%dimen = Input(default=SIZE(input_data, 1), option=dim)
  mr%n = SIZE(input_data, 2)

#ifdef DEBUG_VER

  IF (mr%dimen > mr%n) THEN
    !  unlikely to be correct
    WRITE (*, *) 'KD_TREE_TRANS: likely user error.'
    WRITE (*, *) 'KD_TREE_TRANS: You passed in matrix with D=', mr%dimen
    WRITE (*, *) 'KD_TREE_TRANS: and N=', mr%n
    WRITE (*, *) 'KD_TREE_TRANS: note, that new format is data(1:D,1:N)'
    WRITE (*, *) 'KD_TREE_TRANS: with usually N >> D.'
    WRITE (*, *) 'KD_TREE_TRANS: If N =approx= D, then a k-d tree'
    WRITE (*, *) 'KD_TREE_TRANS: is not an appropriate data structure.'
    STOP
  END IF

#endif

  CALL build_tree(mr)

  mr%sort = Input(default=.FALSE., option=sort)
  mr%rearrange = Input(default=.TRUE., option=rearrange)

  IF (.NOT. mr%rearrange) THEN
    IF (ALLOCATED(mr%rearranged_data)) DEALLOCATE (mr%rearranged_data)
    RETURN
  END IF

  ALLOCATE (mr%rearranged_data(mr%dimen, mr%n))
  DO i = 1, mr%n
    mr%rearranged_data(:, i) = mr%the_data(1:mr%dimen, mr%ind(i))
  END DO

END FUNCTION Kdtree2_create

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE build_tree(tp)
  TYPE(Kdtree2_), INTENT(INOUT) :: tp
  INTEGER :: j
  TYPE(Kdtree2Node_), POINTER :: dummy => NULL()
  ALLOCATE (tp%ind(tp%n))
  DO CONCURRENT(j=1:tp%n)
    tp%ind(j) = j
  END DO
  tp%root => build_tree_for_range(tp, 1, tp%n, dummy)
END SUBROUTINE build_tree

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

RECURSIVE FUNCTION build_tree_for_range(tp, l, u, parent) RESULT(res)
  TYPE(Kdtree2Node_), POINTER :: res
  TYPE(Kdtree2_), INTENT(INOUT) :: tp
  TYPE(Kdtree2Node_), POINTER :: parent
  INTEGER, INTENT(IN) :: l, u

  ! internal variables
  INTEGER :: i, c, m, dimen
  LOGICAL :: recompute, isok
  REAL(kdkind) :: average

  IF (u < l) THEN
    ! no points in this box
    NULLIFY (res)
    RETURN
  END IF

  dimen = tp%dimen
  ALLOCATE (res)
  ALLOCATE (res%box(dimen))

  ! start as a terminal node
  res%cut_dim = 0
  res%cut_val = 0.0
  res%cut_val_left = 0.0
  res%cut_val_right = 0.0
  res%l = l
  res%u = u
  res%left => NULL()
  res%right => NULL()

  isok = (u - l) <= bucket_size
  IF (isok) THEN
    ! always compute true bounding box for terminal nodes.
    DO i = 1, dimen
      CALL spread_in_coordinate(tp, i, l, u, res%box(i))
    END DO
    RETURN
  END IF

  ! First, compute an APPROXIMATE bounding box of all points
  ! associated with this node.

  ! modify approximate bounding box.  This will be an
  ! overestimate of the true bounding box, as we are only recomputing
  ! the bounding box for the dimension that the parent split on.
  !
  ! Going to a true bounding box computation would significantly
  ! increase the time necessary to build the tree, and usually
  ! has only a very small difference.  This box is not used
  ! for searching but only for deciding which coordinate to split on.
  DO i = 1, dimen

    recompute = .TRUE.
    IF (ASSOCIATED(parent)) THEN
      IF (i .NE. parent%cut_dim) THEN
        recompute = .FALSE.
      END IF
    END IF

    IF (recompute) THEN
      CALL spread_in_coordinate(tp, i, l, u, res%box(i))
    ELSE
      res%box(i) = parent%box(i)
    END IF

  END DO

  c = MAXLOC(res%box(1:dimen)%upper - res%box(1:dimen)%lower, 1)
  ! c is the identity of which coordinate has the greatest spread.

  ! select point halfway between min and max, as per A. Moore,
  ! who says this helps in some degenerate cases, or
  ! actual arithmetic average.
  ! actually compute average
  average = SUM(tp%the_data(c, tp%ind(l:u))) / REAL(u - l + 1, kdkind)

  m = select_on_coordinate_value(tp%the_data, tp%ind, c, average, l, u)
  ! moves indexes around

  IF (m < l .OR. m >= u) THEN
    ! All points are on one side, because they are equal or almost equal in
    ! c. Then use the true bounding box. If all points are equal, this is
    ! a terminal node. If not, cut at the lower bound, which always
    ! leaves points on both sides.
    DO i = 1, dimen
      CALL spread_in_coordinate(tp, i, l, u, res%box(i))
    END DO
    c = MAXLOC(res%box(1:dimen)%upper - res%box(1:dimen)%lower, 1)
    IF (res%box(c)%upper <= res%box(c)%lower) RETURN
    m = select_on_coordinate_value(tp%the_data, tp%ind, c, &
                                   res%box(c)%lower, l, u)
  END IF

  res%cut_dim = c
  ! res%cut_val = tp%the_data(c,tp%ind(m))

  res%left => build_tree_for_range(tp, l, m, res)
  res%right => build_tree_for_range(tp, m + 1, u, res)

  ! both children have points, see above
  res%cut_val_right = res%right%box(c)%lower
  res%cut_val_left = res%left%box(c)%upper
  res%cut_val = (res%cut_val_left + res%cut_val_right) / 2

  ! now remake the true bounding box for self.
  ! Since we are taking unions (in effect) of a tree structure,
  ! this is much faster than doing an exhaustive
  ! search over all points
  res%box%upper = MAX(res%left%box%upper, res%right%box%upper)
  res%box%lower = MIN(res%left%box%lower, res%right%box%lower)
END FUNCTION build_tree_for_range

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Move elts of ind around between l and u, so that all points
! <= than alpha (in c cooordinate) are first, and then
! all points > alpha are second.
!
! Algorithm (matt kennel).
!
! Consider the list as having three parts: on the left,
! the points known to be <= alpha.  On the right, the points
! known to be > alpha, and in the middle, the currently unknown
! points.   The algorithm is to scan the unknown points, starting
! from the left, and swapping them so that they are added to
! the left stack or the right stack, as appropriate.
!
! The algorithm finishes when the unknown stack is empty.
INTEGER FUNCTION select_on_coordinate_value(v, ind, c, alpha, li, ui) &
  RESULT(res)
  INTEGER, INTENT(IN) :: c, li, ui
  REAL(kdkind), INTENT(IN) :: alpha
  REAL(kdkind) :: v(1:, 1:)
  INTEGER :: ind(1:)
  INTEGER :: tmp
  INTEGER :: lb, rb

  ! The points known to be <= alpha are in
  ! [l,lb-1]
  !
  ! The points known to be > alpha are in
  ! [rb+1,u].
  !
  ! Therefore we add new points into lb or
  ! rb as appropriate.  When lb=rb
  ! we are done.  We return the location of the last point <= alpha.
  lb = li; rb = ui

  DO WHILE (lb < rb)
    IF (v(c, ind(lb)) <= alpha) THEN
      ! it is good where it is.
      lb = lb + 1
    ELSE
      ! swap it with rb.
      tmp = ind(lb); ind(lb) = ind(rb); ind(rb) = tmp
      rb = rb - 1
    END IF
  END DO

  ! now lb .eq. ub
  IF (v(c, ind(lb)) <= alpha) THEN
    res = lb
  ELSE
    res = lb - 1
  END IF

END FUNCTION select_on_coordinate_value

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE spread_in_coordinate(tp, c, l, u, interv)
  TYPE(Kdtree2_), INTENT(INOUT) :: tp
  TYPE(interval), INTENT(out) :: interv
  INTEGER, INTENT(IN) :: c, l, u
  ! internal variables
  REAL(kdkind) :: last, lmax, lmin, t, smin, smax
  INTEGER :: i, ulocal
  ! REAL(kdkind), POINTER :: v(:, :)
  ! INTEGER, POINTER :: ind(:)

  ASSOCIATE (v => tp%the_data(1:, 1:), ind => tp%ind(1:))
    smin = v(c, ind(l))
    smax = smin
    ulocal = u

    DO i = l + 2, ulocal, 2
      lmin = v(c, ind(i - 1))
      lmax = v(c, ind(i))
      IF (lmin > lmax) THEN
        t = lmin
        lmin = lmax
        lmax = t
      END IF
      IF (smin > lmin) smin = lmin
      IF (smax < lmax) smax = lmax
    END DO

    IF (i == ulocal + 1) THEN
      last = v(c, ind(ulocal))
      IF (smin > last) smin = last
      IF (smax < last) smax = last
    END IF

    interv%lower = smin
    interv%upper = smax
  END ASSOCIATE

END SUBROUTINE spread_in_coordinate

!----------------------------------------------------------------------------
!                                                             Kdtree2_Destroy
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Frees the content of a tree
!
! Frees the memory of the tree and resets its fields. It does not free
! the coordinates that the user gave, and it does not free `tp` itself. For
! a pointer from [[Kdtree2_create]], call `DEALLOCATE` afterwards.
!
! It is safe to call the routine for an empty tree.
!
! Changes:
!   - 2026-12-22: A second call no longer crashes.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_create_test_1.F90)
!
! See also: [[Kdtree2_create]]

SUBROUTINE Kdtree2_Destroy(tp)
  TYPE(Kdtree2_), INTENT(INOUT) :: tp
  !! tree

  IF (ASSOCIATED(tp%root)) CALL destroy_node(tp%root)
  tp%root => NULL()

  tp%dimen = 0
  tp%n = 0
  tp%sort = .FALSE.
  tp%rearrange = .FALSE.
  tp%the_data => NULL()
  IF (ALLOCATED(tp%ind)) DEALLOCATE (tp%ind)
  IF (ALLOCATED(tp%rearranged_data)) DEALLOCATE (tp%rearranged_data)

CONTAINS
  RECURSIVE SUBROUTINE destroy_node(np)
    TYPE(Kdtree2Node_), POINTER :: np

    IF (ASSOCIATED(np%left)) THEN
      CALL destroy_node(np%left)
      NULLIFY (np%left)
    END IF

    IF (ASSOCIATED(np%right)) THEN
      CALL destroy_node(np%right)
      NULLIFY (np%right)
    END IF

    IF (ALLOCATED(np%box)) DEALLOCATE (np%box)
    DEALLOCATE (np)

  END SUBROUTINE destroy_node

END SUBROUTINE Kdtree2_Destroy

!----------------------------------------------------------------------------
!                                                           Kdtree2_n_nearest
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Finds the nearest points
!
! Finds the `nn` points of the tree that are nearest to `qv`.
!
! The results are sorted by distance if the tree was built with
! `sort = .TRUE.`. If not, they come in any order.
!
! If there are fewer than `nn` points, the rest of `results(1:nn)` has
! `idx = -1` and `dis = HUGE`.
!
! Changes:
!   - 2026-12-22: Defined results if there are fewer than `nn` points.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_n_nearest_test_1.F90)
!
! See also: [[Kdtree2_n_nearest_around_point]], [[Kdtree2_r_nearest]]

SUBROUTINE Kdtree2_n_nearest(tp, qv, nn, results)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  REAL(kdkind), TARGET, INTENT(IN) :: qv(:)
  !! coordinates of the query point, at least `tp%dimen` values
  INTEGER, INTENT(IN) :: nn
  !! number of points to find, at least 1
  TYPE(Kdtree2Result_), TARGET, INTENT(INOUT) :: results(:)
  !! index `idx` and squared distance `dis` of the points, at least `nn`

  sr%ballsize = HUGE(1.0_kdkind)
  sr%qv => qv
  sr%nn = nn
  sr%nfound = 0
  sr%centeridx = -1
  sr%correltime = 0
  sr%overflow = .FALSE.

  sr%results => results

  sr%nalloc = nn ! will be checked

  sr%ind => tp%ind
  sr%rearrange = tp%rearrange
  IF (tp%rearrange) THEN
    sr%DATA => tp%rearranged_data
  ELSE
    sr%DATA => tp%the_data
  END IF
  sr%dimen = tp%dimen

  CALL validate_query_storage(nn)
  sr%pq = pq_create(results)

  CALL search(tp%root)

  ! fewer than nn points were found
  results(sr%nfound + 1:nn)%idx = -1
  results(sr%nfound + 1:nn)%dis = HUGE(1.0_kdkind)

  IF (tp%sort) CALL Kdtree2_sort_results(sr%nfound, results)
  RETURN
END SUBROUTINE Kdtree2_n_nearest

!----------------------------------------------------------------------------
!                                              Kdtree2_n_nearest_around_point
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Finds the nearest points around a point of the tree
!
! Finds the `nn` points that are nearest to point `idxin` of the tree.
!
! The search leaves out the points with
! `ABS(index - idxin) < correltime`. So 0 keeps all points, and 1 leaves out
! only the point `idxin` itself. A larger value is useful for time series,
! where points with close indices are related.
!
! The results are sorted by distance if the tree was built with
! `sort = .TRUE.`. If not, they come in any order.
!
! If there are fewer than `nn` points, the rest of `results(1:nn)` has
! `idx = -1` and `dis = HUGE`.
!
! Changes:
!   - 2026-12-22: Defined results if there are fewer than `nn` points.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_n_nearest_test_1.F90)
!
! See also: [[Kdtree2_n_nearest]]

SUBROUTINE Kdtree2_n_nearest_around_point(tp, idxin, correltime, nn, results)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  INTEGER, INTENT(IN) :: idxin
  !! index of a point in the data of the tree
  INTEGER, INTENT(IN) :: correltime
  !! points with an index closer than this to `idxin` are left out
  INTEGER, INTENT(IN) :: nn
  !! number of points to find, at least 1
  TYPE(Kdtree2Result_), TARGET, INTENT(INOUT) :: results(:)
  !! index `idx` and squared distance `dis` of the points, at least `nn`

  ALLOCATE (sr%qv(tp%dimen))
  sr%qv = tp%the_data(1:tp%dimen, idxin)
  ! copy the vector
  sr%ballsize = HUGE(1.0_kdkind)
  sr%centeridx = idxin
  sr%correltime = correltime

  sr%nn = nn
  sr%nfound = 0

  sr%dimen = tp%dimen
  sr%nalloc = nn

  sr%results => results

  sr%ind => tp%ind
  sr%rearrange = tp%rearrange

  IF (sr%rearrange) THEN
    sr%DATA => tp%rearranged_data
  ELSE
    sr%DATA => tp%the_data
  END IF

  CALL validate_query_storage(nn)
  sr%pq = pq_create(results)

  CALL search(tp%root)

  ! fewer than nn points were found
  results(sr%nfound + 1:nn)%idx = -1
  results(sr%nfound + 1:nn)%dis = HUGE(1.0_kdkind)

  IF (tp%sort) CALL Kdtree2_sort_results(sr%nfound, results)
  DEALLOCATE (sr%qv)
  RETURN
END SUBROUTINE Kdtree2_n_nearest_around_point

!----------------------------------------------------------------------------
!                                                           Kdtree2_r_nearest
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Finds all points in a ball
!
! Finds the points whose squared distance to `qv` is at most `r2`.
!
! The results are sorted by distance if the tree was built with
! `sort = .TRUE.`. If not, they come in any order.
!
! If the ball has more than `nalloc` points, `results` has only `nalloc` of
! them, and these are not always the nearest. `nfound` is still the number
! of points in the ball. So test `nfound > nalloc`. A Debug build also
! prints a warning.
!
! Changes:
!   - 2026-12-22: Sorting no longer goes past the end of `results` if
!     `nfound > nalloc`.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_r_nearest_test_1.F90)
!
! See also: [[Kdtree2_r_count]], [[Kdtree2_n_nearest]]

SUBROUTINE Kdtree2_r_nearest(tp, qv, r2, nfound, nalloc, results)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  REAL(kdkind), TARGET, INTENT(IN) :: qv(:)
  !! coordinates of the query point, at least `tp%dimen` values
  REAL(kdkind), INTENT(IN) :: r2
  !! square of the radius
  INTEGER, INTENT(OUT) :: nfound
  !! number of points in the ball, can be more than `nalloc`
  INTEGER, INTENT(IN) :: nalloc
  !! number of results that can be stored
  TYPE(Kdtree2Result_), TARGET, INTENT(INOUT) :: results(:)
  !! index `idx` and squared distance `dis` of the points, at least `nalloc`

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: msg = &
           '[Warning] :: return from Kdtree2_r_nearest found more neighbors' &
                             //CHAR_LF// &
               'than storage was provided for.  Answer is NOT smallest ball' &
                             //CHAR_LF// &
            'KD_TREE_TRANS: with that number of neighbors!  I.e. it is wrong.'
#endif

  !
  sr%qv => qv
  sr%ballsize = r2
  sr%nn = 0 ! flag for fixed ball search
  sr%nfound = 0
  sr%centeridx = -1
  sr%correltime = 0

  sr%results => results

  CALL validate_query_storage(nalloc)
  sr%nalloc = nalloc
  sr%overflow = .FALSE.
  sr%ind => tp%ind
  sr%rearrange = tp%rearrange

  IF (tp%rearrange) THEN
    sr%DATA => tp%rearranged_data
  ELSE
    sr%DATA => tp%the_data
  END IF
  sr%dimen = tp%dimen

  CALL search(tp%root)
  nfound = sr%nfound
  ! results holds at most nalloc points
  IF (tp%sort) CALL Kdtree2_sort_results(MIN(nfound, nalloc), results)

#ifdef DEBUG_VER

  IF (sr%overflow) THEN
    CALL Errormsg( &
      msg=msg, &
      file=__FILE__, &
      line=__LINE__, &
      routine="Kdtree2_r_nearest()", &
      unitno=stderr)
  END IF

#endif

END SUBROUTINE Kdtree2_r_nearest

!----------------------------------------------------------------------------
!                                              Kdtree2_r_nearest_around_point
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Finds all points in a ball around a point of the tree
!
! Finds the points whose squared distance to point `idxin` of the tree is
! at most `r2`.
!
! The search leaves out the points with
! `ABS(index - idxin) < correltime`. So 0 keeps all points, and 1 leaves out
! only the point `idxin` itself. A larger value is useful for time series,
! where points with close indices are related.
!
! The results are sorted by distance if the tree was built with
! `sort = .TRUE.`. If not, they come in any order.
!
! If the ball has more than `nalloc` points, `results` has only `nalloc` of
! them, and these are not always the nearest. `nfound` is still the number
! of points in the ball. So test `nfound > nalloc`. A Debug build also
! prints a warning.
!
! Changes:
!   - 2026-12-22: Sorting no longer goes past the end of `results` if
!     `nfound > nalloc`.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_r_nearest_test_1.F90)
!
! See also: [[Kdtree2_r_nearest]]

SUBROUTINE Kdtree2_r_nearest_around_point(tp, idxin, correltime, r2, &
                                          nfound, nalloc, results)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  INTEGER, INTENT(IN) :: idxin
  !! index of a point in the data of the tree
  INTEGER, INTENT(IN) :: correltime
  !! points with an index closer than this to `idxin` are left out
  INTEGER, INTENT(IN) :: nalloc
  !! number of results that can be stored
  REAL(kdkind), INTENT(IN) :: r2
  !! square of the radius
  INTEGER, INTENT(OUT) :: nfound
  !! number of points in the ball, can be more than `nalloc`
  TYPE(Kdtree2Result_), TARGET, INTENT(INOUT) :: results(:)
  !! index `idx` and squared distance `dis` of the points, at least `nalloc`

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: msg = &
               'warning! return from Kdtree2_r_nearest found more neighbors' &
                             //CHAR_LF// &
               'than storage was provided for.  Answer is NOT smallest ball' &
                             //CHAR_LF// &
                           'with that number of neighbors!  I.e. it is wrong.'
#endif

  ALLOCATE (sr%qv(tp%dimen))
  sr%qv = tp%the_data(1:tp%dimen, idxin) ! copy the vector
  sr%ballsize = r2
  sr%nn = 0 ! flag for fixed r search
  sr%nfound = 0
  sr%centeridx = idxin
  sr%correltime = correltime

  sr%results => results

  sr%nalloc = nalloc
  sr%overflow = .FALSE.

  CALL validate_query_storage(nalloc)

  sr%ind => tp%ind
  sr%rearrange = tp%rearrange

  IF (tp%rearrange) THEN
    sr%DATA => tp%rearranged_data
  ELSE
    sr%DATA => tp%the_data
  END IF
  sr%rearrange = tp%rearrange
  sr%dimen = tp%dimen

  CALL search(tp%root)
  nfound = sr%nfound
  ! results holds at most nalloc points
  IF (tp%sort) CALL Kdtree2_sort_results(MIN(nfound, nalloc), results)

#ifdef DEBUG_VER

  IF (sr%overflow) THEN
    CALL Errormsg(msg=msg, file=__FILE__, line=__LINE__, &
                  routine="Kdtree2_r_nearest_around_point()", unitno=stderr)
  END IF

#endif

  DEALLOCATE (sr%qv)
END SUBROUTINE Kdtree2_r_nearest_around_point

!----------------------------------------------------------------------------
!                                                             Kdtree2_r_count
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Counts the points in a ball
!
! Returns the number of points whose squared distance to `qv` is at most
! `r2`. Use it to find the size of `results` for [[Kdtree2_r_nearest]].
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_r_nearest_test_1.F90)
!
! See also: [[Kdtree2_r_nearest]]

FUNCTION Kdtree2_r_count(tp, qv, r2) RESULT(nfound)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  REAL(kdkind), TARGET, INTENT(IN) :: qv(:)
  !! coordinates of the query point, at least `tp%dimen` values
  REAL(kdkind), INTENT(IN) :: r2
  !! square of the radius
  INTEGER :: nfound
  !! number of points in the ball

  INTRINSIC HUGE

  sr%qv => qv
  sr%ballsize = r2

  sr%nn = 0 ! flag for fixed r search
  sr%nfound = 0
  sr%centeridx = -1
  sr%correltime = 0

  NULLIFY (sr%results) ! for some reason, FTN 95 chokes on '=> null()'

  sr%nalloc = 0 ! we do not allocate any storage but that's OK
  ! for counting.
  sr%ind => tp%ind
  sr%rearrange = tp%rearrange
  IF (tp%rearrange) THEN
    sr%DATA => tp%rearranged_data
  ELSE
    sr%DATA => tp%the_data
  END IF
  sr%dimen = tp%dimen

  sr%overflow = .FALSE.

  CALL search(tp%root)

  nfound = sr%nfound

END FUNCTION Kdtree2_r_count

!----------------------------------------------------------------------------
!                                                Kdtree2_r_count_around_point
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Counts the points in a ball around a point of the tree
!
! Returns the number of points whose squared distance to point `idxin` of
! the tree is at most `r2`.
!
! The search leaves out the points with
! `ABS(index - idxin) < correltime`. So 0 keeps all points, and 1 leaves out
! only the point `idxin` itself. A larger value is useful for time series,
! where points with close indices are related.
!
! Changes:
!   - 2026-12-22: Fixed a memory leak.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_r_nearest_test_1.F90)
!
! See also: [[Kdtree2_r_count]]

FUNCTION Kdtree2_r_count_around_point(tp, idxin, correltime, r2) &
  RESULT(nfound)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  INTEGER, INTENT(IN) :: idxin
  !! index of a point in the data of the tree
  INTEGER, INTENT(IN) :: correltime
  !! points with an index closer than this to `idxin` are left out
  REAL(kdkind), INTENT(IN) :: r2
  !! square of the radius
  INTEGER :: nfound
  !! number of points in the ball

  ALLOCATE (sr%qv(tp%dimen))
  sr%qv = tp%the_data(1:tp%dimen, idxin)
  sr%ballsize = r2

  sr%nn = 0 ! flag for fixed r search
  sr%nfound = 0
  sr%centeridx = idxin
  sr%correltime = correltime
  NULLIFY (sr%results)

  sr%nalloc = 0 ! we do not allocate any storage but that's OK
  ! for counting.

  sr%ind => tp%ind
  sr%rearrange = tp%rearrange

  IF (sr%rearrange) THEN
    sr%DATA => tp%rearranged_data
  ELSE
    sr%DATA => tp%the_data
  END IF
  sr%dimen = tp%dimen

  sr%overflow = .FALSE.

  CALL search(tp%root)

  nfound = sr%nfound
  DEALLOCATE (sr%qv)

END FUNCTION Kdtree2_r_count_around_point

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-10
! summary:  check storage when run in debug mode

SUBROUTINE validate_query_storage(n)
  INTEGER, INTENT(IN) :: n

#ifdef DEBUG_VER

  CHARACTER(*), PARAMETER :: msg = "Not enough storage for results"
  LOGICAL(LGT) :: problem

  problem = SIZE(sr%results, 1) .LT. n
  IF (problem) THEN
    CALL ErrorMsg( &
      msg=msg, &
      line=__LINE__, &
      unitno=stderr, &
      file=__FILE__, &
      routine="validate_query_storage()")
    STOP
  END IF

#endif

END SUBROUTINE validate_query_storage

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! distance between iv[1:n] and qv[1:n]
! .. Function Return Value ..
! re-implemented to improve vectorization.
FUNCTION square_distance(d, iv, qv) RESULT(res)
  REAL(kdkind) :: res
  INTEGER :: d
  REAL(kdkind) :: iv(:), qv(:)
  res = SUM((iv(1:d) - qv(1:d))**2)
END FUNCTION square_distance

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! This is the innermost core routine of the kd-tree search.  Along
! with "process_terminal_node", it is the performance bottleneck.
!
! This version uses a logically complete secondary search of
! "box in bounds", whether the sear
RECURSIVE SUBROUTINE search(node)
  TYPE(Kdtree2Node_), POINTER :: node

  !  internal variables
  TYPE(Kdtree2Node_), POINTER :: ncloser, nfarther
  INTEGER :: cut_dim, i
  REAL(kdkind) :: qval, dis
  REAL(kdkind) :: ballsize
  REAL(kdkind), POINTER :: qv(:)
  TYPE(interval), POINTER :: box(:)
  LOGICAL(LGT) :: isok

  ! a tree without points has no root
  IF (.NOT. ASSOCIATED(node)) RETURN

  isok = (ASSOCIATED(node%left) .AND. ASSOCIATED(node%right)) .EQV. .FALSE.

  IF (isok) THEN

    ! we are on a terminal node
    IF (sr%nn .EQ. 0) THEN
      CALL process_terminal_node_fixedball(node)
    ELSE
      CALL process_terminal_node(node)
    END IF
    RETURN

  END IF

  ! we are not on a terminal node
  qv => sr%qv(1:)
  cut_dim = node%cut_dim
  qval = qv(cut_dim)

  IF (qval < node%cut_val) THEN
    ncloser => node%left
    nfarther => node%right
    dis = (node%cut_val_right - qval)**2
    !  extra = node%cut_val - qval
  ELSE
    ncloser => node%right
    nfarther => node%left
    dis = (node%cut_val_left - qval)**2
    !  extra = qval- node%cut_val_left
  END IF

  IF (ASSOCIATED(ncloser)) CALL search(ncloser)

  ! we may need to search the second node.
  isok = ASSOCIATED(nfarther)
  IF (.NOT. isok) RETURN

  ballsize = sr%ballsize
  ! dis=extra**2

  isok = dis <= ballsize
  IF (.NOT. isok) RETURN

  ! we do this separately as going on the first cut dimen is often
  ! a good idea.
  ! note that if extra**2 < sr%ballsize, then the next
  ! check will also be false.
  box => node%box(1:)
  DO i = 1, sr%dimen
    IF (i .NE. cut_dim) THEN
      dis = dis + dis2_from_bnd(qv(i), box(i)%lower, box(i)%upper)
      IF (dis > ballsize) RETURN
    END IF
  END DO

  ! if we are still here then we need to search mroe.
  CALL search(nfarther)

END SUBROUTINE search

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

REAL(kdkind) FUNCTION dis2_from_bnd(x, amin, amax) RESULT(res)
  REAL(kdkind), INTENT(IN) :: x, amin, amax
  LOGICAL(LGT) :: isok

  res = 0.0

  isok = x > amax
  IF (isok) THEN
    res = (x - amax)**2
    RETURN
  END IF

  isok = x < amin
  IF (isok) res = (amin - x)**2
END FUNCTION dis2_from_bnd

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Look for actual near neighbors in 'node', and update
! the search results on the sr data structure.
SUBROUTINE process_terminal_node(node)
  TYPE(Kdtree2Node_), POINTER :: node
  !
  REAL(kdkind), POINTER :: qv(:)
  INTEGER, POINTER :: ind(:)
  REAL(kdkind), POINTER :: DATA(:, :)
  !
  INTEGER :: dimen, i, indexofi, k, centeridx, correltime
  REAL(kdkind) :: ballsize, sd, newpri
  LOGICAL :: rearrange
  TYPE(pq), POINTER :: pqp
  !
  ! copy values from sr to local variables
  !
  !
  ! Notice, making local pointers with an EXPLICIT lower bound
  ! seems to generate faster code.
  ! why?  I don't know.
  qv => sr%qv(1:)
  pqp => sr%pq
  dimen = sr%dimen
  ballsize = sr%ballsize
  rearrange = sr%rearrange
  ind => sr%ind(1:)
  DATA => sr%DATA(1:, 1:)
  centeridx = sr%centeridx
  correltime = sr%correltime

  !    doing_correl = (centeridx >= 0)  ! Do we have a decorrelation window?
  !    include_point = .true.    ! by default include all points
  ! search through terminal bucket.

  mainloop: DO i = node%l, node%u
    IF (rearrange) THEN
      sd = 0.0
      DO k = 1, dimen
        sd = sd + (DATA(k, i) - qv(k))**2
        IF (sd > ballsize) CYCLE mainloop
      END DO
      indexofi = ind(i) ! only read it if we have not broken out
    ELSE
      indexofi = ind(i)
      sd = 0.0
      DO k = 1, dimen
        sd = sd + (DATA(k, indexofi) - qv(k))**2
        IF (sd > ballsize) CYCLE mainloop
      END DO
    END IF

    IF (centeridx > 0) THEN ! doing correlation interval?
      IF (ABS(indexofi - centeridx) < correltime) CYCLE mainloop
    END IF

    !
    ! two choices for any point.  The list so far is either undersized,
    ! or it is not.
    !
    ! If it is undersized, then add the point and its distance
    ! unconditionally.  If the point added fills up the working
    ! list then set the sr%ballsize, maximum distance bound (largest distance
    ! on list) to be that distance, instead of the initialized +infinity.
    !
    ! If the running list is full size, then compute the
    ! distance but break out immediately if it is larger
    ! than sr%ballsize, "best squared distance" (of the largest element),
    ! as it cannot be a good neighbor.
    !
    ! Once computed, compare to best_square distance.
    ! if it is smaller, then delete the previous largest
    ! element and add the new one.

    IF (sr%nfound .LT. sr%nn) THEN
      !
      ! add this point unconditionally to fill list.
      !
      sr%nfound = sr%nfound + 1
      newpri = pq_insert(pqp, sd, indexofi)
      IF (sr%nfound .EQ. sr%nn) ballsize = newpri
      ! we have just filled the working list.
      ! put the best square distance to the maximum value
      ! on the list, which is extractable from the PQ.

    ELSE
      !
      ! now, if we get here,
      ! we know that the current node has a squared
      ! distance smaller than the largest one on the list, and
      ! belongs on the list.
      ! Hence we replace that with the current one.
      !
      ballsize = pq_replace_max(pqp, sd, indexofi)
    END IF
  END DO mainloop
  !
  ! Reset sr variables which may have changed during loop
  !
  sr%ballsize = ballsize

END SUBROUTINE process_terminal_node

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Look for actual near neighbors in 'node', and update
! the search results on the sr data structure, i.e.
! save all within a fixed ball.
SUBROUTINE process_terminal_node_fixedball(node)
  TYPE(Kdtree2Node_), POINTER :: node
  !
  REAL(kdkind), POINTER :: qv(:)
  INTEGER, POINTER :: ind(:)
  REAL(kdkind), POINTER :: DATA(:, :)
  !
  INTEGER :: nfound
  INTEGER :: dimen, i, indexofi, k
  INTEGER :: centeridx, correltime, nn
  REAL(kdkind) :: ballsize, sd
  LOGICAL :: rearrange

  ! copy values from sr to local variables
  qv => sr%qv(1:)
  dimen = sr%dimen
  ballsize = sr%ballsize
  rearrange = sr%rearrange
  ind => sr%ind(1:)
  DATA => sr%DATA(1:, 1:)
  centeridx = sr%centeridx
  correltime = sr%correltime
  nn = sr%nn ! number to search for
  nfound = sr%nfound

  ! search through terminal bucket.
  mainloop: DO i = node%l, node%u

    !
    ! two choices for any point.  The list so far is either undersized,
    ! or it is not.
    !
    ! If it is undersized, then add the point and its distance
    ! unconditionally.  If the point added fills up the working
    ! list then set the sr%ballsize, maximum distance bound
    ! (largest distance on list) to be that distance,
    ! instead of the initialized +infinity.
    !
    ! If the running list is full size, then compute the
    ! distance but break out immediately if it is larger
    ! than sr%ballsize, "best squared distance" (of the largest element),
    ! as it cannot be a good neighbor.
    !
    ! Once computed, compare to best_square distance.
    ! if it is smaller, then delete the previous largest
    ! element and add the new one.

    ! which index to the point do we use?

    IF (rearrange) THEN
      sd = 0.0
      DO k = 1, dimen
        sd = sd + (DATA(k, i) - qv(k))**2
        IF (sd > ballsize) CYCLE mainloop
      END DO
      indexofi = ind(i) ! only read it if we have not broken out
    ELSE
      indexofi = ind(i)
      sd = 0.0
      DO k = 1, dimen
        sd = sd + (DATA(k, indexofi) - qv(k))**2
        IF (sd > ballsize) CYCLE mainloop
      END DO
    END IF

    IF (centeridx > 0) THEN ! doing correlation interval?
      IF (ABS(indexofi - centeridx) < correltime) CYCLE mainloop
    END IF

    nfound = nfound + 1
    IF (nfound .GT. sr%nalloc) THEN
      ! oh nuts, we have to add another one to the tree but
      ! there isn't enough room.
      sr%overflow = .TRUE.
    ELSE
      sr%results(nfound)%dis = sd
      sr%results(nfound)%idx = indexofi
    END IF
  END DO mainloop

  ! Reset sr variables which may have changed during loop
  sr%nfound = nfound
END SUBROUTINE process_terminal_node_fixedball

!----------------------------------------------------------------------------
!                                               Kdtree2_n_nearest_brute_force
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Finds the nearest points without the tree
!
! Compares `qv` with all points. It is slow, so use it only in tests. The
! results are always sorted by distance.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_n_nearest_test_1.F90)
!
! See also: [[Kdtree2_n_nearest]]

SUBROUTINE Kdtree2_n_nearest_brute_force(tp, qv, nn, results)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  REAL(kdkind), INTENT(IN) :: qv(:)
  !! coordinates of the query point, at least `tp%dimen` values
  INTEGER, INTENT(IN) :: nn
  !! number of points to find, at least 1
  TYPE(Kdtree2Result_), INTENT(INOUT) :: results(:)
  !! index `idx` and squared distance `dis` of the points, at least `nn`

  INTEGER :: i, j, k
  REAL(kdkind), ALLOCATABLE :: all_distances(:)
  ! ..
  ALLOCATE (all_distances(tp%n))
  DO i = 1, tp%n
    all_distances(i) = square_distance(tp%dimen, qv, tp%the_data(:, i))
  END DO
  ! now find 'n' smallest distances
  DO i = 1, nn
    results(i)%dis = HUGE(1.0_kdkind)
    results(i)%idx = -1
  END DO
  DO i = 1, tp%n
    IF (all_distances(i) < results(nn)%dis) THEN
      ! insert it somewhere on the list
      DO j = 1, nn
        IF (all_distances(i) < results(j)%dis) EXIT
      END DO
      ! now we know 'j'
      DO k = nn - 1, j, -1
        results(k + 1) = results(k)
      END DO
      results(j)%dis = all_distances(i)
      results(j)%idx = i
    END IF
  END DO
  DEALLOCATE (all_distances)
END SUBROUTINE Kdtree2_n_nearest_brute_force

!----------------------------------------------------------------------------
!                                               Kdtree2_r_nearest_brute_force
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Finds all points in a ball without the tree
!
! Compares `qv` with all points. It is slow, so use it only in tests. The
! results are always sorted by distance.
!
! At most `SIZE(results)` points are stored, and `nfound` is not more than
! this size.
!
! Changes:
!   - 2026-12-22: Points at the distance `r2` are in the ball, as in
!     [[Kdtree2_r_nearest]].
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_r_nearest_test_1.F90)
!
! See also: [[Kdtree2_r_nearest]]

SUBROUTINE Kdtree2_r_nearest_brute_force(tp, qv, r2, nfound, results)
  TYPE(Kdtree2_), TARGET, INTENT(INOUT) :: tp
  !! tree
  REAL(kdkind), INTENT(IN) :: qv(:)
  !! coordinates of the query point, at least `tp%dimen` values
  REAL(kdkind), INTENT(IN) :: r2
  !! square of the radius
  INTEGER, INTENT(OUT) :: nfound
  !! number of points stored in `results`
  TYPE(Kdtree2Result_), INTENT(INOUT) :: results(:)
  !! index `idx` and squared distance `dis` of the points

  INTEGER :: i, nalloc
  REAL(kdkind), ALLOCATABLE :: all_distances(:)
  ! ..
  ALLOCATE (all_distances(tp%n))
  DO i = 1, tp%n
    all_distances(i) = square_distance(tp%dimen, qv, tp%the_data(:, i))
  END DO

  nfound = 0
  nalloc = SIZE(results, 1)

  DO i = 1, tp%n
    IF (all_distances(i) <= r2) THEN
      ! insert it somewhere on the list
      IF (nfound .LT. nalloc) THEN
        nfound = nfound + 1
        results(nfound)%dis = all_distances(i)
        results(nfound)%idx = i
      END IF
    END IF
  END DO
  DEALLOCATE (all_distances)

  CALL Kdtree2_sort_results(nfound, results)

END SUBROUTINE Kdtree2_r_nearest_brute_force

!----------------------------------------------------------------------------
!                                                        Kdtree2_sort_results
!----------------------------------------------------------------------------

!> author: Matthew Kennel
! date: 2024-04-10
! summary: Sorts results by distance
!
! Sorts `results(1:nfound)` by increasing distance. Use it after a search
! in a tree that was built with `sort = .FALSE.`.
!
! Examples
!
! - [test 1](|base|Kdtree2/examples/Kdtree2_n_nearest_test_1.F90)
!
! See also: [[Kdtree2_n_nearest]], [[Kdtree2_r_nearest]]

SUBROUTINE Kdtree2_sort_results(nfound, results)
  INTEGER, INTENT(IN) :: nfound
  !! number of results to sort
  TYPE(Kdtree2Result_), TARGET, INTENT(INOUT) :: results(:)
  !! results to sort
  IF (nfound .GT. 1) CALL heapsort_struct(results, nfound)
END SUBROUTINE Kdtree2_sort_results

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Sort a(1:n) in ascending order
SUBROUTINE heapsort_struct(a, n)
  INTEGER, INTENT(IN) :: n
  TYPE(Kdtree2Result_), INTENT(INOUT) :: a(:)

  TYPE(Kdtree2Result_) :: VALUE ! temporary value
  INTEGER :: i, j
  INTEGER :: ileft, iright

  ileft = n / 2 + 1
  iright = n

  IF (n .EQ. 1) RETURN

  DO
    IF (ileft > 1) THEN
      ileft = ileft - 1
      VALUE = a(ileft)
    ELSE
      VALUE = a(iright)
      a(iright) = a(1)
      iright = iright - 1
      IF (iright == 1) THEN
        a(1) = VALUE
        RETURN
      END IF
    END IF

    i = ileft
    j = 2 * ileft
    DO WHILE (j <= iright)
      IF (j < iright) THEN
        IF (a(j)%dis < a(j + 1)%dis) j = j + 1
      END IF
      IF (VALUE%dis < a(j)%dis) THEN
        a(i) = a(j); 
        i = j
        j = j + j
      ELSE
        j = iright + 1
      END IF
    END DO
    a(i) = VALUE

  END DO
END SUBROUTINE heapsort_struct

END MODULE Kdtree2_Module
