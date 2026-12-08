! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, jj, kk
tsize = SIZE(obj) * SIZE(indx)

! A position outside 1:obj(ii)%tsize gives 0, as in Get11
kk = 0
DO ii = 1, SIZE(obj)
  DO jj = 1, SIZE(indx)
    kk = kk + 1
    isok = (indx(jj) .GE. 1) .AND. (indx(jj) .LE. obj(ii)%tsize)
    IF (isok) THEN
      ans(kk) = INT(obj(ii)%val(indx(jj)), _KIND_)
    ELSE
      ans(kk) = 0
    END IF
  END DO
END DO
