LOGICAL :: isok, abool, ex, acase
INTEGER(I4B) :: ii, fac, tsize

ex = .FALSE.
IF (PRESENT(isExpand)) ex = isExpand

fac = 1
IF (PRESENT(expandFactor)) fac = expandFactor

isok = ALLOCATED(mat)

acase = isok .AND. (.NOT. ex)
IF (acase) THEN
  ! the loops below use the bounds 1:row
  abool = SIZE(mat) .NE. row .OR. LBOUND(mat, 1) .NE. 1

  IF (abool) THEN
    DEALLOCATE (mat)
    ALLOCATE (mat(row))
  END IF

  ! CALL setzeros
  DO CONCURRENT(ii=1:row)
    mat(ii) = ZEROVALUE
  END DO
  RETURN
END IF

acase = isok .AND. ex
IF (acase) THEN

  tsize = SIZE(mat)
  abool = tsize .LT. row
  IF (abool) tsize = ExpandSize(row, fac)
  abool = abool .OR. LBOUND(mat, 1) .NE. 1
  IF (abool) THEN
    DEALLOCATE (mat)
    ALLOCATE (mat(tsize))
    ! a new allocation can be larger than the request: zero all of it
    mat = ZEROVALUE
    RETURN
  END IF

  DO CONCURRENT(ii=1:row)
    mat(ii) = ZEROVALUE
  END DO
  RETURN
END IF

! not allocated: allocate exactly row entries, as for rank 2 and 3
ALLOCATE (mat(row))
DO CONCURRENT(ii=1:row)
  mat(ii) = ZEROVALUE
END DO
! CALL setzeros
