! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, jj
tsize = MAX((iend - istart + stride) / stride, 0)

! A position outside 1:obj%tsize gives 0, as in Get9
jj = 0
DO ii = istart, iend, stride
  jj = jj + 1
  isok = (ii .GE. 1) .AND. (ii .LE. obj%tsize)
  IF (isok) THEN
    ans(jj) = INT(obj%val(ii), _KIND_)
  ELSE
    ans(jj) = 0
  END IF
END DO
