! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, jj, tsize

CALL Reallocate(val, SIZE(obj) * SIZE(indx))

! A position outside 1:obj(ii)%tsize gives 0
tsize = 0
DO ii = 1, SIZE(obj)
  DO jj = 1, SIZE(indx)
    tsize = tsize + 1
    isok = (indx(jj) .GE. 1) .AND. (indx(jj) .LE. obj(ii)%tsize)
    IF (isok) THEN
      val(tsize) = INT(obj(ii)%val(indx(jj)), _KIND_)
    ELSE
      val(tsize) = 0
    END IF
  END DO
END DO
