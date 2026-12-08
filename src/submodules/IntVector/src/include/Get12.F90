! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, jj, tsize

tsize = MAX((iend - istart + stride) / stride, 0)
CALL Reallocate(val, tsize * SIZE(obj))

! A position outside 1:obj(ii)%tsize gives 0
tsize = 0
DO ii = 1, SIZE(obj)
  DO jj = istart, iend, stride
    tsize = tsize + 1
    isok = (jj .GE. 1) .AND. (jj .LE. obj(ii)%tsize)
    IF (isok) THEN
      val(tsize) = INT(obj(ii)%val(jj), _KIND_)
    ELSE
      val(tsize) = 0
    END IF
  END DO
END DO
