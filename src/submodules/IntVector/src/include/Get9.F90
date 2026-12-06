! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, tsize
tsize = MAX((iend - istart + stride) / stride, 0)
CALL Reallocate(val, tsize)

! A position outside 1:obj%tsize gives 0
tsize = 0
DO ii = istart, iend, stride
  tsize = tsize + 1
  isok = (ii .GE. 1) .AND. (ii .LE. obj%tsize)
  IF (isok) THEN
    val(tsize) = INT(obj%val(ii), _KIND_)
  ELSE
    val(tsize) = 0
  END IF
END DO
