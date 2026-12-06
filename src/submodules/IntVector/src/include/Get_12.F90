! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, jj, kk
tsize = MAX((iend - istart + stride) / stride, 0) * SIZE(obj)

! A position outside 1:obj(ii)%tsize gives 0, as in Get12
kk = 0
DO ii = 1, SIZE(obj)
  DO jj = istart, iend, stride
    kk = kk + 1
    isok = (jj .GE. 1) .AND. (jj .LE. obj(ii)%tsize)
    IF (isok) THEN
      ans(kk) = INT(obj(ii)%val(jj), _KIND_)
    ELSE
      ans(kk) = 0
    END IF
  END DO
END DO
