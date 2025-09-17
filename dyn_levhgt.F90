MODULE dyn_levhgt
  IMPLICIT NONE
  INTEGER :: prev_y = -1, prev_doy = -1
  CHARACTER(LEN=256) :: tmpl = ""
  CHARACTER(LEN=16)  :: layout = "GRID"
CONTAINS

  SUBROUTINE dynlev_init(file_template, layout_in)
    CHARACTER(*), INTENT(IN) :: file_template, layout_in
    tmpl   = ADJUSTL(file_template)
    layout = ADJUSTL(layout_in)
    prev_y = -1; prev_doy = -1
  END SUBROUTINE dynlev_init

  !---- GRID updater: (imax,jmax) array, NO 'ncell' dummy ----
  SUBROUTINE dynlev_update_if_needed(lev, imax, jmax, y, doy)
    REAL(4), INTENT(INOUT) :: lev(:,:)
    INTEGER, INTENT(IN)    :: imax, jmax, y, doy
    IF (tmpl == "" .OR. y<0 .OR. doy<1) RETURN
    IF (y == prev_y .AND. doy == prev_doy) RETURN
    CALL read_levhgt_day_grid(lev, imax, jmax, y, doy)
    prev_y = y; prev_doy = doy
  END SUBROUTINE dynlev_update_if_needed

  !---- UCELL updater: 1D active-cell vector ----
  SUBROUTINE dynlev_update_if_needed_ucell(lev_uc, ncell, y, doy)
    REAL(4), INTENT(INOUT) :: lev_uc(:)
    INTEGER, INTENT(IN)    :: ncell, y, doy
    IF (tmpl == "" .OR. y<0 .OR. doy<1) RETURN
    IF (y == prev_y .AND. doy == prev_doy) RETURN
    CALL read_levhgt_day_ucell(lev_uc, ncell, y, doy)
    prev_y = y; prev_doy = doy
  END SUBROUTINE dynlev_update_if_needed_ucell

  SUBROUTINE build_fname(y, fname)
    INTEGER, INTENT(IN) :: y
    CHARACTER(LEN=*), INTENT(OUT) :: fname
    CHARACTER(LEN=256) :: s
    INTEGER :: p
    s = tmpl
    p = INDEX(s, "%Y")
    IF (p>0) WRITE(s(p:p+3), '(I4.4)') y
    fname = TRIM(s)
  END SUBROUTINE build_fname

  SUBROUTINE read_levhgt_day_grid(lev, imax, jmax, y, doy)
    REAL(4), INTENT(OUT) :: lev(imax,jmax)
    INTEGER,  INTENT(IN) :: imax, jmax, y, doy
    CHARACTER(LEN=256) :: fname
    INTEGER :: fu
    INTEGER(KIND=8) :: pos, filesize, bytes_per_slice, nrec, iday
    CALL build_fname(y, fname)
    bytes_per_slice = INT(int(imax,8)*int(jmax,8),8)*4_8
    OPEN(NEWUNIT=fu, FILE=fname, ACCESS='STREAM', FORM='UNFORMATTED', STATUS='OLD', CONVERT='LITTLE_ENDIAN')
    INQUIRE(UNIT=fu, SIZE=filesize)
    IF (filesize<=0_8) STOP "LEVHGT file empty"
    nrec = filesize / bytes_per_slice
    iday = MIN(MAX(1, doy), INT(nrec))
    pos  = (iday-1_8)*bytes_per_slice
    READ(fu, POS=pos+1) lev
    CLOSE(fu)
  END SUBROUTINE read_levhgt_day_grid

  SUBROUTINE read_levhgt_day_ucell(lev_uc, ncell, y, doy)
    REAL(4), INTENT(OUT) :: lev_uc(ncell)
    INTEGER,  INTENT(IN) :: ncell, y, doy
    CHARACTER(LEN=256) :: fname
    INTEGER :: fu
    INTEGER(KIND=8) :: pos, filesize, bytes_per_slice, nrec, iday
    CALL build_fname(y, fname)
    bytes_per_slice = INT(ncell,8)*4_8
    OPEN(NEWUNIT=fu, FILE=fname, ACCESS='STREAM', FORM='UNFORMATTED', STATUS='OLD', CONVERT='LITTLE_ENDIAN')
    INQUIRE(UNIT=fu, SIZE=filesize)
    nrec = filesize / bytes_per_slice
    iday = MIN(MAX(1, doy), INT(nrec))
    pos  = (iday-1_8)*bytes_per_slice
    READ(fu, POS=pos+1) lev_uc
    CLOSE(fu)
  END SUBROUTINE read_levhgt_day_ucell

END MODULE dyn_levhgt
