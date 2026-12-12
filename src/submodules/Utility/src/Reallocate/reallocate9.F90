

! Each vector is reallocated by the rank-1 Reallocate, so it follows the
! same rule:
! - not allocated: allocate exactly n entries
! - isExpand false or absent: reallocate if the size is not n
! - isExpand true: keep the vector if it has at least n entries,
!   else allocate n * expandFactor entries
! A new allocation is set to zero in full; a kept vector only in its
! first n entries.

CALL Reallocate(A, nA, isExpand, expandFactor)
CALL Reallocate(IA, nIA, isExpand, expandFactor)
CALL Reallocate(JA, nJA, isExpand, expandFactor)
