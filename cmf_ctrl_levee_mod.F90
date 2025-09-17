MODULE CMF_CTRL_LEVEE_MOD
!==========================================================
!* PURPOSE: CaMa-Flood flood stage with levee scheme + dynamic levee height support
!
! (C) Y. Tanaka & D.Yamazaki (U-Tokyo)  Mar 2022
!     Dynamic levee extension & refactor: 2025
!
!* CONTAINS:
! -- CMF_LEVEE_NMLIST         : Read setting from namelist
! -- CMF_LEVEE_INIT           : Initialize levee scheme
! -- LEVEE_UPDATE_DAILY       : (NEW) Hot-update levee height and recompute stage params
! -- CMF_LEVEE_FLDSTG         : Calculate flood stage considering levee
! -- CMF_LEVEE_OPT_PTHOUT     : Bifurcation scheme with levee consideration
!
! Licensed under the Apache License, Version 2.0.
!==========================================================
USE PARKIND1,                ONLY: JPIM, JPRB, JPRM, JPRD
USE YOS_CMF_INPUT,           ONLY: LOGNAM, IMIS
! --- NEW: dynamic levee reader
USE dyn_levhgt,              ONLY: dynlev_init, dynlev_update_if_needed, dynlev_update_if_needed_ucell
!============================
IMPLICIT NONE
SAVE

!*** NAMELIST/NLEVEE/
!*** Levee Map (static files, still read; dynamic can override heights each day)
CHARACTER(LEN=256)             ::  CLEVHGT         !! LEVEE HEIGHT from RIVER (static map; used if dynamic off)
CHARACTER(LEN=256)             ::  CLEVFRC         !! Unprotected fraction. Relative levee distance from RIVER

NAMELIST/NLEVEE/  CLEVHGT, CLEVFRC

!*** Levee Parameters from map (vector, UCELL order)
REAL(KIND=JPRB),ALLOCATABLE    ::  D2LEVHGT(:,:)        !! LEVEE crown height [m] above river bed
REAL(KIND=JPRB),ALLOCATABLE    ::  D2LEVFRC(:,:)        !! relative distance [0-1]; 0 near channel, 1 catchment edge

!*** Levee stage parameters (derived)
REAL(KIND=JPRB),ALLOCATABLE    ::  D2BASHGT(:,:)        !! levee base height [m]
REAL(KIND=JPRB),ALLOCATABLE    ::  D2LEVDST(:,:)        !! absolute distance levee–river [m]
REAL(KIND=JPRB),ALLOCATABLE    ::  D2LEVBASSTO(:,:)     !! storage @ levee base [m3]
REAL(KIND=JPRB),ALLOCATABLE    ::  D2LEVTOPSTO(:,:)     !! storage @ levee crown (river side) [m3]
REAL(KIND=JPRB),ALLOCATABLE    ::  D2LEVFILSTO(:,:)     !! storage when protected side just reaches levee top [m3]

CONTAINS
!####################################################################
!* CONTAINS:
! -- CMF_LEVEE_NMLIST         : Read setting from namelist
! -- CMF_LEVEE_INIT           : Initialize levee data/maps
! -- LEVEE_UPDATE_DAILY       : (NEW) Update daily levee height & recompute params
! -- CMF_LEVEE_FLDSTG         : Calculate staging with levee
! -- CMF_LEVEE_OPT_PTHOUT     : Bifurcation with levee
!####################################################################

SUBROUTINE CMF_LEVEE_NMLIST
! Read levee map settings (static file paths)
USE YOS_CMF_INPUT,      ONLY: CSETFILE,NSETFILE
USE CMF_UTILS_MOD,      ONLY: INQUIRE_FID
IMPLICIT NONE
!================================================
WRITE(LOGNAM,*) ""
WRITE(LOGNAM,*) "!---------------------!"
NSETFILE=INQUIRE_FID()
OPEN(NSETFILE,FILE=CSETFILE,STATUS="OLD")
WRITE(LOGNAM,*) "CMF::LEVEE_NMLIST: namelist OPEN in unit: ", TRIM(CSETFILE), NSETFILE 

CLEVHGT   ="NONE"
CLEVFRC   ="NONE"

REWIND(NSETFILE)
READ(NSETFILE,NML=NLEVEE)

WRITE(LOGNAM,*)   "=== NAMELIST, NLEVEE ==="
WRITE(LOGNAM,*)   "CLEVHGT   : ", TRIM(CLEVHGT)   
WRITE(LOGNAM,*)   "CLEVFRC   : ", TRIM(CLEVFRC)   

CLOSE(NSETFILE)
WRITE(LOGNAM,*) "CMF::LEVEE_NMLIST: end" 

END SUBROUTINE CMF_LEVEE_NMLIST
!####################################################################


SUBROUTINE CMF_LEVEE_INIT
USE YOS_CMF_INPUT,      ONLY: TMPNAM, NX, NY, NLFP
USE YOS_CMF_INPUT,      ONLY: LEVHGT_MODE, LEVHGT_FILE_TEMPLATE, LEVHGT_LAYOUT
USE YOS_CMF_MAP,        ONLY: NSEQMAX, NSEQALL
USE YOS_CMF_MAP,        ONLY: D2GRAREA, D2RIVLEN, D2RIVWTH, D2FLDHGT, &
                             & D2FLDGRD, D2RIVSTOMAX, D2FLDSTOMAX, DFRCINC
USE CMF_UTILS_MOD,      ONLY: mapR2vecD, INQUIRE_FID
IMPLICIT NONE
! local
REAL(KIND=JPRM)            ::  R2TEMP(NX,NY)
INTEGER(KIND=JPIM)         ::  FID
!####################################################################
WRITE(LOGNAM,*) ""
WRITE(LOGNAM,*) "!---------------------!"
WRITE(LOGNAM,*) "CMF::LEVEE_INIT: initialize levee"

!********************
! [1] Read Levee Parameter Map (static baseline)
WRITE(LOGNAM,*) "CMF::LEVEE_INIT: read levee parameter files"

ALLOCATE( D2LEVHGT(NSEQMAX,1) )
ALLOCATE( D2LEVFRC(NSEQMAX,1) )
D2LEVHGT(:,:)   = 0._JPRB
D2LEVFRC(:,:)   = 0._JPRB

FID=INQUIRE_FID()

WRITE(LOGNAM,*)'INIT_LEVEE: levee crown height : ',TRIM(CLEVHGT)
OPEN(FID,FILE=CLEVHGT,FORM='UNFORMATTED',ACCESS='DIRECT',RECL=4*NX*NY)
READ(FID,REC=1) R2TEMP(:,:)
CLOSE(FID)
CALL mapR2vecD(R2TEMP,D2LEVHGT)

WRITE(LOGNAM,*)'INIT_LEVEE: distance from levee to river : ',TRIM(CLEVFRC)
FID=INQUIRE_FID()
OPEN(FID,FILE=CLEVFRC,FORM='UNFORMATTED',ACCESS='DIRECT',RECL=4*NX*NY)
READ(FID,REC=1) R2TEMP(:,:)
CLOSE(FID)
CALL mapR2vecD(R2TEMP,D2LEVFRC)

!*******************************
! [1.5] If dynamic levee enabled, init the dynamic reader (no read yet)
IF (LEVHGT_MODE == 1) THEN
  WRITE(LOGNAM,*) 'CMF::LEVEE_INIT: dynamic levee enabled; init dynlev with: ', TRIM(LEVHGT_FILE_TEMPLATE), ' layout=', TRIM(LEVHGT_LAYOUT)
  CALL dynlev_init(LEVHGT_FILE_TEMPLATE, LEVHGT_LAYOUT)
END IF

!*******************************
! [2] Allocate/zero derived arrays & compute stage params (from current D2LEVHGT/D2LEVFRC)
WRITE(LOGNAM,*) "CMF::LEVEE_INIT: compute flood stage parameters considering levee"

ALLOCATE( D2BASHGT(NSEQMAX,1) )
ALLOCATE( D2LEVDST(NSEQMAX,1) )
ALLOCATE( D2LEVBASSTO(NSEQMAX,1) )
ALLOCATE( D2LEVTOPSTO(NSEQMAX,1) )
ALLOCATE( D2LEVFILSTO(NSEQMAX,1) )

D2FLDSTOMAX(:,:,:) = 0._JPRD   !! max floodplain storage by layer
D2FLDGRD(:,:,:)    = 0._JPRB   !! floodplain topo gradient by layer
DFRCINC = REAL(NLFP,KIND=JPRB)**(-1._JPRB)   !! layer fraction
D2LEVBASSTO(:,:) = 0._JPRB
D2LEVTOPSTO(:,:) = 0._JPRB
D2LEVFILSTO(:,:) = 0._JPRB

CALL LEVEE_RECOMPUTE_STAGE_PARAMS()

END SUBROUTINE CMF_LEVEE_INIT
!####################################################################


SUBROUTINE LEVEE_UPDATE_DAILY(year, doy)
! NEW: daily hot-update of levee height + recompute derived parameters
USE YOS_CMF_INPUT,      ONLY: NX, NY
USE YOS_CMF_INPUT,      ONLY: LEVHGT_MODE, LEVHGT_LAYOUT
USE YOS_CMF_MAP,        ONLY: NSEQALL
USE CMF_UTILS_MOD,      ONLY: mapR2vecD
IMPLICIT NONE
INTEGER, INTENT(IN) :: year, doy

! local buffers for dynamic read
REAL(KIND=4), ALLOCATABLE :: BUF_UC(:)
REAL(KIND=4), ALLOCATABLE :: BUF_GRID(:,:)
REAL(KIND=JPRM), ALLOCATABLE :: TMPMAP(:,:)

IF (LEVHGT_MODE /= 1) RETURN

SELECT CASE (ADJUSTL(LEVHGT_LAYOUT(1:1)))
CASE ('U','u')   ! UCELL layout (vector, active cells)
  ALLOCATE(BUF_UC(NSEQALL))
  CALL dynlev_update_if_needed_ucell(BUF_UC, NSEQALL, year, doy)
  D2LEVHGT(1:NSEQALL,1) = REAL(BUF_UC, KIND=JPRB)
  DEALLOCATE(BUF_UC)

CASE DEFAULT     ! GRID layout (NX x NY)
  ALLOCATE(BUF_GRID(NX,NY))
  CALL dynlev_update_if_needed(BUF_GRID, NX, NY, year, doy)
  ALLOCATE(TMPMAP(NX,NY))
  TMPMAP(:,:) = REAL(BUF_GRID, KIND=JPRM)
  CALL mapR2vecD(TMPMAP, D2LEVHGT)
  DEALLOCATE(TMPMAP)
  DEALLOCATE(BUF_GRID)
END SELECT

! Recompute all derived levee stage parameters for the new daily heights
CALL LEVEE_RECOMPUTE_STAGE_PARAMS()

WRITE(LOGNAM,*) 'LEVEE_UPDATE_DAILY: updated levee height for Y=',year,' DOY=',doy

END SUBROUTINE LEVEE_UPDATE_DAILY
!####################################################################


SUBROUTINE LEVEE_RECOMPUTE_STAGE_PARAMS()
! Private helper: recompute derived levee stage params from D2LEVHGT/D2LEVFRC
USE YOS_CMF_INPUT,      ONLY: NLFP
USE YOS_CMF_MAP,        ONLY: NSEQALL
USE YOS_CMF_MAP,        ONLY: D2GRAREA, D2RIVLEN, D2RIVWTH, D2FLDHGT, &
                             & D2FLDGRD, D2RIVSTOMAX, D2FLDSTOMAX, DFRCINC
IMPLICIT NONE
! locals
INTEGER(KIND=JPIM) :: ISEQ, I, ILEV
REAL(KIND=JPRB)    :: DSTO_add, DSTO_fil, DHGTPRE, DWTH_inc, DWTH_fil, DWTH_add, DHGTNOW, DHGTDIF

! normalize frc/lev and build floodplain layer geometry
!$OMP PARALLEL DO SIMD PRIVATE(ISEQ)
DO ISEQ=1, NSEQALL
  IF( D2LEVHGT(ISEQ,1)<=0._JPRB )THEN
    D2LEVHGT(ISEQ,1)=0._JPRB
    D2LEVFRC(ISEQ,1)=1._JPRB   !! no levee -> treat as fully unprotected
  ENDIF
  D2LEVFRC(ISEQ,1)=MAX(0._JPRB,MIN(1._JPRB,D2LEVFRC(ISEQ,1)))
END DO
!$OMP END PARALLEL DO SIMD

! Floodplain layer storages/gradients (without levee) – identical to INIT logic
!$OMP PARALLEL DO PRIVATE(ISEQ,I,DSTO_fil,DHGTPRE,DWTH_inc,DSTO_add)
DO ISEQ=1, NSEQALL
  DSTO_fil = D2RIVSTOMAX(ISEQ,1)
  DHGTPRE = 0._JPRB
  DWTH_inc = D2GRAREA(ISEQ,1) * D2RIVLEN(ISEQ,1)**(-1.) * DFRCINC
  DO I=1, NLFP
    DSTO_add = D2RIVLEN(ISEQ,1) * ( D2RIVWTH(ISEQ,1) + DWTH_inc*(REAL(I,KIND=JPRB)-0.5_JPRB) ) * (D2FLDHGT(ISEQ,1,I)-DHGTPRE)
    D2FLDSTOMAX(ISEQ,1,I) = DSTO_fil + DSTO_add
    D2FLDGRD(ISEQ,1,I)    = (D2FLDHGT(ISEQ,1,I)-DHGTPRE) * DWTH_inc**(-1._JPRB)
    DSTO_fil = D2FLDSTOMAX(ISEQ,1,I)
    DHGTPRE  = D2FLDHGT(ISEQ,1,I)
  END DO
END DO
!$OMP END PARALLEL DO

! Compute levee stage params per reach
!$OMP PARALLEL DO PRIVATE(ISEQ,ILEV,I,DSTO_fil,DWTH_fil,DHGTPRE,DWTH_inc,DWTH_add,DHGTNOW,DHGTDIF,DSTO_add)
DO ISEQ=1, NSEQALL
  IF( D2LEVHGT(ISEQ,1) == 0._JPRB )THEN
    D2BASHGT(ISEQ,1)   = 1.E18_JPRB
    D2LEVDST(ISEQ,1)   = 1.E18_JPRB
    D2LEVBASSTO(ISEQ,1)= 1.E18_JPRB
    D2LEVTOPSTO(ISEQ,1)= 1.E18_JPRB
    D2LEVFILSTO(ISEQ,1)= 1.E18_JPRB
  ELSE
    ! [1] base/top storages (river side only)
    DSTO_fil = D2RIVSTOMAX(ISEQ,1)
    DHGTPRE  = 0._JPRB
    DWTH_fil = 0._JPRB
    DWTH_inc = D2GRAREA(ISEQ,1) * D2RIVLEN(ISEQ,1)**(-1.) * DFRCINC
    D2LEVDST(ISEQ,1) = D2LEVFRC(ISEQ,1) * DWTH_inc*NLFP

    ILEV = INT( D2LEVFRC(ISEQ,1)*NLFP ) + 1
    IF( ILEV>=2 )THEN
      DSTO_fil = D2FLDSTOMAX(ISEQ,1,ILEV-1)
      DHGTPRE  = D2FLDHGT(ISEQ,1,ILEV-1)
      DWTH_fil = DWTH_inc * (ILEV-1)
    ENDIF

    IF( ILEV<=NLFP )THEN
      DWTH_add = D2LEVDST(ISEQ,1) - DWTH_fil
      DHGTNOW  = DWTH_add * D2FLDGRD(ISEQ,1,ILEV)
      D2BASHGT(ISEQ,1) = DHGTNOW + DHGTPRE
      D2LEVHGT(ISEQ,1) = MAX( D2LEVHGT(ISEQ,1), D2BASHGT(ISEQ,1) )

      DSTO_add = ( DWTH_add*0.5_JPRB + DWTH_fil + D2RIVWTH(ISEQ,1) ) * DHGTNOW * D2RIVLEN(ISEQ,1)
      D2LEVBASSTO(ISEQ,1) = DSTO_fil + DSTO_add

      DHGTDIF = D2LEVHGT(ISEQ,1) - D2BASHGT(ISEQ,1)
      D2LEVTOPSTO(ISEQ,1) = D2LEVBASSTO(ISEQ,1) + ( D2LEVDST(ISEQ,1)+D2RIVWTH(ISEQ,1) ) * DHGTDIF * D2RIVLEN(ISEQ,1)
    ELSE
      D2BASHGT(ISEQ,1)   = DHGTPRE
      D2LEVHGT(ISEQ,1)   = MAX( D2LEVHGT(ISEQ,1), D2BASHGT(ISEQ,1) )
      D2LEVBASSTO(ISEQ,1)= DSTO_fil
      DHGTDIF            = D2LEVHGT(ISEQ,1) - D2BASHGT(ISEQ,1)
      D2LEVTOPSTO(ISEQ,1)= D2LEVBASSTO(ISEQ,1) + ( D2LEVDST(ISEQ,1)+D2RIVWTH(ISEQ,1) ) * DHGTDIF * D2RIVLEN(ISEQ,1)
    ENDIF

    ! [2] fill storage (both sides)
    I=1
    DSTO_fil = D2RIVSTOMAX(ISEQ,1)
    DWTH_fil = D2RIVWTH(ISEQ,1)
    DHGTPRE  = 0._JPRB
    DO WHILE( D2LEVHGT(ISEQ,1) > D2FLDHGT(ISEQ,1,I) .AND. I<=NLFP )
      DSTO_fil = D2FLDSTOMAX(ISEQ,1,I)
      DWTH_fil = DWTH_fil + DWTH_inc
      DHGTPRE  = D2FLDHGT(ISEQ,1,I)
      I=I+1
      IF( I>NLFP ) EXIT
    END DO

    IF( I<=NLFP )THEN
      DHGTNOW = D2LEVHGT(ISEQ,1) - DHGTPRE
      DWTH_add = DHGTNOW / D2FLDGRD(ISEQ,1,I)
      DSTO_add = ( DWTH_add*0.5_JPRB + DWTH_fil ) * DHGTNOW * D2RIVLEN(ISEQ,1)
      D2LEVFILSTO(ISEQ,1) = DSTO_fil + DSTO_add
    ELSE
      DHGTNOW = D2LEVHGT(ISEQ,1) - DHGTPRE
      DSTO_add = DWTH_fil * DHGTNOW * D2RIVLEN(ISEQ,1)
      D2LEVFILSTO(ISEQ,1) = DSTO_fil + DSTO_add
    ENDIF
  ENDIF
END DO
!$OMP END PARALLEL DO

END SUBROUTINE LEVEE_RECOMPUTE_STAGE_PARAMS
!####################################################################


SUBROUTINE CMF_LEVEE_FLDSTG
! ================================================
! calculate river and floodplain staging considering levee
! ================================================
USE YOS_CMF_INPUT  ,ONLY: NLFP
USE YOS_CMF_MAP    ,ONLY: NSEQALL
USE YOS_CMF_MAP    ,ONLY: D2GRAREA, D2RIVLEN, D2RIVWTH, D2RIVELV, D2RIVSTOMAX, D2FLDSTOMAX, D2FLDGRD, DFRCINC, D2FLDHGT
USE YOS_CMF_PROG   ,ONLY: P2RIVSTO, P2FLDSTO
USE YOS_CMF_DIAG   ,ONLY: D2RIVDPH, D2FLDDPH, D2FLDFRC, D2FLDARE, D2SFCELV, D2STORGE
USE YOS_CMF_DIAG   ,ONLY: P0GLBSTOPRE2, P0GLBSTONEW2, P0GLBRIVSTO, P0GLBFLDSTO, P0GLBLEVSTO, P0GLBFLDARE
!! levee specific data
USE YOS_CMF_PROG   ,ONLY: P2LEVSTO
USE YOS_CMF_DIAG   ,ONLY: D2LEVDPH
IMPLICIT NONE

!*** LOCAL
INTEGER(KIND=JPIM),SAVE ::  ISEQ, I, ILEV
REAL(KIND=JPRD),SAVE    ::  PSTOALL
REAL(KIND=JPRB),SAVE    ::  DSTOALL,DSTO_add,DSTO_fil,DWTH_add,DWTH_fil,DDPH_fil,DDPH_add,DWTH_inc
!$OMP THREADPRIVATE (I,ILEV,DSTOALL,DSTO_add,DSTO_fil,DWTH_add,DWTH_fil,DDPH_fil,DDPH_add,DWTH_inc,PSTOALL)
!!==============================
P0GLBSTOPRE2=0._JPRD
P0GLBSTONEW2=0._JPRD
P0GLBRIVSTO =0._JPRD
P0GLBFLDSTO =0._JPRD
P0GLBLEVSTO =0._JPRD
P0GLBFLDARE =0._JPRD

!$OMP PARALLEL DO REDUCTION(+:P0GLBSTOPRE2)
DO ISEQ=1, NSEQALL
  PSTOALL = P2RIVSTO(ISEQ,1) + P2FLDSTO(ISEQ,1) + P2LEVSTO(ISEQ,1)
  DSTOALL = REAL( PSTOALL, KIND=JPRB)
  P0GLBSTOPRE2     = P0GLBSTOPRE2 + PSTOALL

  DWTH_inc = D2GRAREA(ISEQ,1) / D2RIVLEN(ISEQ,1) * DFRCINC

  IF( DSTOALL > D2RIVSTOMAX(ISEQ,1) )THEN
    ! Case-1: under levee base (only river side between river–levee)
    IF( DSTOALL < D2LEVBASSTO(ISEQ,1) )THEN 
      I=1
      DSTO_fil = D2RIVSTOMAX(ISEQ,1)
      DWTH_fil = D2RIVWTH(ISEQ,1)
      DDPH_fil = 0._JPRB

      DO WHILE( DSTOALL > D2FLDSTOMAX(ISEQ,1,I) .AND. I<=NLFP )
        DSTO_fil = D2FLDSTOMAX(ISEQ,1,I)
        DWTH_fil = DWTH_fil + DWTH_inc
        DDPH_fil = DDPH_fil + D2FLDGRD(ISEQ,1,I) * DWTH_inc
        I=I+1
        IF( I>NLFP ) EXIT
      END DO

      IF( I<=NLFP )THEN
        DSTO_add =  DSTOALL - DSTO_fil
        DWTH_add = -DWTH_fil + ( DWTH_fil**2._JPRB + 2._JPRB*DSTO_add / D2RIVLEN(ISEQ,1) / D2FLDGRD(ISEQ,1,I) )**0.5_JPRB
        D2FLDDPH(ISEQ,1) = DDPH_fil + D2FLDGRD(ISEQ,1,I) * DWTH_add
      ELSE
        DSTO_add = DSTOALL - DSTO_fil
        DWTH_add = 0._JPRB
        D2FLDDPH(ISEQ,1) = DDPH_fil + DSTO_add / DWTH_fil / D2RIVLEN(ISEQ,1)
      ENDIF

      P2RIVSTO(ISEQ,1) = D2RIVSTOMAX(ISEQ,1) + D2RIVLEN(ISEQ,1) * D2RIVWTH(ISEQ,1) * D2FLDDPH(ISEQ,1)
      D2RIVDPH(ISEQ,1) = REAL(P2RIVSTO(ISEQ,1),KIND=JPRB) / D2RIVLEN(ISEQ,1) / D2RIVWTH(ISEQ,1)
      P2FLDSTO(ISEQ,1) = MAX(PSTOALL - P2RIVSTO(ISEQ,1), 0._JPRD)
      D2FLDFRC(ISEQ,1) = (-D2RIVWTH(ISEQ,1) + DWTH_fil + DWTH_add ) / (DWTH_inc*NLFP)
      D2FLDFRC(ISEQ,1) = MAX(0._JPRB, MIN(1._JPRB, D2FLDFRC(ISEQ,1)))
      D2FLDARE(ISEQ,1) = D2GRAREA(ISEQ,1)*D2FLDFRC(ISEQ,1)
      P2LEVSTO(ISEQ,1) = 0._JPRD
      D2LEVDPH(ISEQ,1) = 0._JPRB

    ! Case-2: between base and crown (river side only)
    ELSEIF( DSTOALL < D2LEVTOPSTO(ISEQ,1) )THEN 
      DSTO_add = DSTOALL - D2LEVBASSTO(ISEQ,1)
      DWTH_add = D2LEVDST(ISEQ,1) + D2RIVWTH(ISEQ,1)
      D2FLDDPH(ISEQ,1) = D2BASHGT(ISEQ,1) + DSTO_add / DWTH_add / D2RIVLEN(ISEQ,1)

      P2RIVSTO(ISEQ,1) = D2RIVSTOMAX(ISEQ,1) + D2RIVLEN(ISEQ,1) * D2RIVWTH(ISEQ,1) * D2FLDDPH(ISEQ,1)
      D2RIVDPH(ISEQ,1) = REAL(P2RIVSTO(ISEQ,1),KIND=JPRB) / D2RIVLEN(ISEQ,1) / D2RIVWTH(ISEQ,1)
      P2FLDSTO(ISEQ,1) = MAX(PSTOALL - P2RIVSTO(ISEQ,1), 0._JPRD)
      D2FLDFRC(ISEQ,1) = D2LEVFRC(ISEQ,1)
      D2FLDARE(ISEQ,1) = D2GRAREA(ISEQ,1)*D2FLDFRC(ISEQ,1)
      P2LEVSTO(ISEQ,1) = 0._JPRD
      D2LEVDPH(ISEQ,1) = 0._JPRB

    ! Case-3: river side full, protected side below crown
    ELSEIF( DSTOALL < D2LEVFILSTO(ISEQ,1) )THEN 
      D2FLDDPH(ISEQ,1) = D2LEVHGT(ISEQ,1)
      P2RIVSTO(ISEQ,1) = D2RIVSTOMAX(ISEQ,1) + D2RIVLEN(ISEQ,1) * D2RIVWTH(ISEQ,1) * D2FLDDPH(ISEQ,1)
      D2RIVDPH(ISEQ,1) = REAL(P2RIVSTO(ISEQ,1),KIND=JPRB) / D2RIVLEN(ISEQ,1) / D2RIVWTH(ISEQ,1)

      P2FLDSTO(ISEQ,1) = MAX(D2LEVTOPSTO(ISEQ,1) - P2RIVSTO(ISEQ,1), 0._JPRD)
      P2LEVSTO(ISEQ,1) = MAX(PSTOALL - P2RIVSTO(ISEQ,1) - P2FLDSTO(ISEQ,1), 0._JPRD)

      ILEV=INT( D2LEVFRC(ISEQ,1)*NLFP )+1
      DSTO_fil = D2LEVTOPSTO(ISEQ,1)
      DWTH_fil = 0._JPRB
      DDPH_fil = 0._JPRB
      I=ILEV
      DO WHILE( I<=NLFP )
        DSTO_add = ( D2LEVDST(ISEQ,1)+D2RIVWTH(ISEQ,1) ) * ( D2LEVHGT(ISEQ,1)-D2FLDHGT(ISEQ,1,I) ) * D2RIVLEN(ISEQ,1) 
        IF( DSTOALL < D2FLDSTOMAX(ISEQ,1,I) + DSTO_add ) EXIT
        DSTO_fil = D2FLDSTOMAX(ISEQ,1,I) + DSTO_add
        DWTH_fil = DFRCINC*D2GRAREA(ISEQ,1)/D2RIVLEN(ISEQ,1)*I - D2LEVDST(ISEQ,1)
        DDPH_fil = D2FLDHGT(ISEQ,1,I) - D2BASHGT(ISEQ,1)
        I=I+1
        IF( I>NLFP ) EXIT
      END DO

      IF( I<=NLFP )THEN
        DSTO_add = PSTOALL - (P2RIVSTO(ISEQ,1)+P2FLDSTO(ISEQ,1)) - (DSTO_fil - (D2LEVTOPSTO(ISEQ,1)-P2RIVSTO(ISEQ,1)))
        ! above line keeps algebra consistent with upstream calc; alternative forms ok
        DWTH_add = -DWTH_fil + ( DWTH_fil**2._JPRB + 2._JPRB*DSTO_add / D2RIVLEN(ISEQ,1) / D2FLDGRD(ISEQ,1,I) )**0.5_JPRB
        DDPH_add = DWTH_add * D2FLDGRD(ISEQ,1,I)
        D2LEVDPH(ISEQ,1) = D2BASHGT(ISEQ,1) + DDPH_fil + DDPH_add

        D2FLDFRC(ISEQ,1) = ( DWTH_fil + D2LEVDST(ISEQ,1) ) / ( (D2GRAREA(ISEQ,1)/D2RIVLEN(ISEQ,1)) )
        D2FLDFRC(ISEQ,1) = MAX(0._JPRB, MIN(1._JPRB, D2FLDFRC(ISEQ,1)))
        D2FLDARE(ISEQ,1) = D2GRAREA(ISEQ,1)*D2FLDFRC(ISEQ,1)
      ELSE
        DSTO_add = PSTOALL - (P2RIVSTO(ISEQ,1)+P2FLDSTO(ISEQ,1)) - (DSTO_fil - (D2LEVTOPSTO(ISEQ,1)-P2RIVSTO(ISEQ,1)))
        DDPH_add = DSTO_add / DWTH_fil / D2RIVLEN(ISEQ,1)
        D2LEVDPH(ISEQ,1) = D2BASHGT(ISEQ,1) + DDPH_fil + DDPH_add
        D2FLDFRC(ISEQ,1) = 1._JPRB
        D2FLDARE(ISEQ,1) = D2GRAREA(ISEQ,1)
      ENDIF

    ! Case-4: above levee crown (both exceed crown)
    ELSE 
      I=1
      DSTO_fil = D2RIVSTOMAX(ISEQ,1)
      DWTH_fil = D2RIVWTH(ISEQ,1)
      DDPH_fil = 0._JPRB
      DO WHILE( DSTOALL > D2FLDSTOMAX(ISEQ,1,I) .AND. I<=NLFP)
        DSTO_fil = D2FLDSTOMAX(ISEQ,1,I)
        DWTH_fil = DWTH_fil + DWTH_inc
        DDPH_fil = DDPH_fil + D2FLDGRD(ISEQ,1,I) * DWTH_inc
        I=I+1
        IF( I>NLFP ) EXIT
      END DO

      IF( I<=NLFP )THEN
        DSTO_add =  DSTOALL - DSTO_fil
        DWTH_add = -DWTH_fil + ( DWTH_fil**2._JPRB + 2._JPRB*DSTO_add / D2RIVLEN(ISEQ,1) / D2FLDGRD(ISEQ,1,I) )**0.5_JPRB
        D2FLDDPH(ISEQ,1) = DDPH_fil + D2FLDGRD(ISEQ,1,I) * DWTH_add
      ELSE
        DSTO_add = DSTOALL - DSTO_fil
        DWTH_add = 0._JPRB
        D2FLDDPH(ISEQ,1) = DDPH_fil + DSTO_add / DWTH_fil / D2RIVLEN(ISEQ,1)
      ENDIF

      D2FLDFRC(ISEQ,1) = (-D2RIVWTH(ISEQ,1) + DWTH_fil + DWTH_add ) / (DFRCINC*D2GRAREA(ISEQ,1)/D2RIVLEN(ISEQ,1))
      D2FLDFRC(ISEQ,1) = MAX(0._JPRB, MIN(1._JPRB, D2FLDFRC(ISEQ,1)))
      D2FLDARE(ISEQ,1) = D2GRAREA(ISEQ,1)*D2FLDFRC(ISEQ,1)

      P2RIVSTO(ISEQ,1) = D2RIVSTOMAX(ISEQ,1) + D2RIVLEN(ISEQ,1) * D2RIVWTH(ISEQ,1) * D2FLDDPH(ISEQ,1)
      D2RIVDPH(ISEQ,1) = REAL(P2RIVSTO(ISEQ,1),KIND=JPRB) / D2RIVLEN(ISEQ,1) / D2RIVWTH(ISEQ,1)

      DSTO_add = ( D2FLDDPH(ISEQ,1)-D2LEVHGT(ISEQ,1) ) * (D2LEVDST(ISEQ,1)+D2RIVWTH(ISEQ,1)) * D2RIVLEN(ISEQ,1)
      P2FLDSTO(ISEQ,1) = MAX( D2LEVTOPSTO(ISEQ,1) + DSTO_add - P2RIVSTO(ISEQ,1), 0._JPRD )
      P2LEVSTO(ISEQ,1) = MAX( PSTOALL - P2RIVSTO(ISEQ,1) - P2FLDSTO(ISEQ,1), 0._JPRD )
      D2LEVDPH(ISEQ,1) = D2FLDDPH(ISEQ,1)
    ENDIF

  ELSE
    ! Case-0: only channel
    P2RIVSTO(ISEQ,1) = PSTOALL
    D2RIVDPH(ISEQ,1) = MAX( DSTOALL / D2RIVLEN(ISEQ,1) / D2RIVWTH(ISEQ,1), 0._JPRB )
    P2FLDSTO(ISEQ,1) = 0._JPRD
    D2FLDDPH(ISEQ,1) = 0._JPRB
    D2FLDFRC(ISEQ,1) = 0._JPRB
    D2FLDARE(ISEQ,1) = 0._JPRB
    P2LEVSTO(ISEQ,1) = 0._JPRD
    D2LEVDPH(ISEQ,1) = 0._JPRB
  ENDIF
END DO
!$OMP END PARALLEL DO

!$OMP PARALLEL DO SIMD REDUCTION(+:P0GLBSTONEW2,P0GLBRIVSTO,P0GLBFLDSTO,P0GLBLEVSTO,P0GLBFLDARE)
DO ISEQ=1, NSEQALL
  D2SFCELV(ISEQ,1) = D2RIVELV(ISEQ,1) + D2RIVDPH(ISEQ,1)
  D2STORGE(ISEQ,1) = REAL(P2RIVSTO(ISEQ,1) + P2FLDSTO(ISEQ,1)+ P2LEVSTO(ISEQ,1), KIND=JPRB)

  P0GLBSTONEW2     = P0GLBSTONEW2 + P2RIVSTO(ISEQ,1) + P2FLDSTO(ISEQ,1) + P2LEVSTO(ISEQ,1)
  P0GLBRIVSTO      = P0GLBRIVSTO  + P2RIVSTO(ISEQ,1)
  P0GLBFLDSTO      = P0GLBFLDSTO  + P2FLDSTO(ISEQ,1)
  P0GLBLEVSTO      = P0GLBLEVSTO  + P2LEVSTO(ISEQ,1)
  P0GLBFLDARE      = P0GLBFLDARE  + D2FLDARE(ISEQ,1)
END DO
!$OMP END PARALLEL DO SIMD

END SUBROUTINE CMF_LEVEE_FLDSTG
!####################################################################


SUBROUTINE CMF_LEVEE_OPT_PTHOUT
! realistic bifurcation considering levee
USE PARKIND1,           ONLY: JPIM, JPRB, JPRD
USE YOS_CMF_INPUT,      ONLY: DT, PGRV
USE YOS_CMF_MAP,        ONLY: NSEQMAX, NSEQALL, NPTHOUT, NPTHLEV, PTH_UPST, PTH_DOWN, PTH_DST, &
                            & PTH_ELV, PTH_WTH, PTH_MAN, I2MASK
USE YOS_CMF_MAP,        ONLY: D2ELEVTN, D2RIVELV
USE YOS_CMF_PROG,       ONLY: D1PTHFLW, D1PTHFLW_PRE, D2RIVDPH_PRE
USE YOS_CMF_DIAG,       ONLY: D2LEVDPH, D2SFCELV, D2STORGE, D1PTHFLWSUM
IMPLICIT NONE
!*** Local
REAL(KIND=JPRB)    ::  D2SFCELV_LEV(NSEQMAX,1)                  !! water surface elev protected [m]
REAL(KIND=JPRB)    ::  D2SFCELV_PRE(NSEQMAX,1)                  !! water surface elev (t-1) [m]

INTEGER(KIND=JPIM),SAVE ::  IPTH, ILEV, ISEQ, ISEQP, JSEQP
REAL(KIND=JPRB),SAVE    ::  DSLP, DFLW, DOUT_pr, DFLW_pr, DFLW_im, RATE
!$OMP THREADPRIVATE        (DSLP, DFLW, DOUT_pr, DFLW_pr, DFLW_im, RATE, ILEV, ISEQP, JSEQP)
!================================================
!$OMP PARALLEL DO SIMD
DO ISEQ=1, NSEQALL
  IF( D2LEVFRC(ISEQ,1)<1.0_JPRB )THEN
    D2SFCELV_LEV(ISEQ,1) = D2ELEVTN(ISEQ,1)+D2LEVDPH(ISEQ,1)
  ELSE
    D2SFCELV_LEV(ISEQ,1) = D2SFCELV(ISEQ,1)
  ENDIF
  D2SFCELV_PRE(ISEQ,1) = D2RIVELV(ISEQ,1)+D2RIVDPH_PRE(ISEQ,1)
END DO
!$OMP END PARALLEL DO SIMD

D1PTHFLW(:,:) = 0._JPRB
!$OMP PARALLEL DO
DO IPTH=1, NPTHOUT  
  ISEQP=PTH_UPST(IPTH)
  JSEQP=PTH_DOWN(IPTH)
  IF (ISEQP<=0 .OR. JSEQP<=0 ) CYCLE
  IF (I2MASK(ISEQP,1) == 1 .OR. I2MASK(JSEQP,1) == 1 ) CYCLE

  ! [1] channel bifurcation
  DSLP  = (D2SFCELV(ISEQP,1)-D2SFCELV(JSEQP,1)) / PTH_DST(IPTH)
  DSLP = max(-0.005_JPRB,min(0.005_JPRB,DSLP))
  ILEV=1
  DFLW    = MAX(D2SFCELV(ISEQP,1),D2SFCELV(JSEQP,1)) - PTH_ELV(IPTH,ILEV) 
  DFLW    = MAX(DFLW,0._JPRB)
  DFLW_pr = MAX(D2SFCELV_PRE(ISEQP,1),D2SFCELV_PRE(JSEQP,1)) - PTH_ELV(IPTH,ILEV)
  DFLW_pr = MAX(DFLW_pr,0._JPRB)
  DFLW_im = MERGE( (DFLW*DFLW_pr)**0.5_JPRB, DFLW, DFLW_pr>0._JPRB )

  IF( DFLW_im>1.E-5_JPRB )THEN
    DOUT_pr = D1PTHFLW_PRE(IPTH,ILEV) / PTH_WTH(IPTH,ILEV)
    D1PTHFLW(IPTH,ILEV) = PTH_WTH(IPTH,ILEV) * ( DOUT_pr + PGRV*DT*DFLW_im*DSLP ) &
           / ( 1._JPRB + PGRV*DT*PTH_MAN(ILEV)**2._JPRB * ABS(DOUT_pr)*DFLW_im**(-7._JPRB/3._JPRB) )
  ELSE
    D1PTHFLW(IPTH,ILEV) = 0._JPRB
  ENDIF

  ! [2] overland bifurcation (protected side surface)
  IF( NPTHLEV<=1 ) CYCLE
  DSLP  = (D2SFCELV_LEV(ISEQP,1)-D2SFCELV_LEV(JSEQP,1)) / PTH_DST(IPTH)
  DSLP = max(-0.005_JPRB,min(0.005_JPRB,DSLP))      

  DO ILEV=2, NPTHLEV
    DFLW = MAX(D2SFCELV_LEV(ISEQP,1),D2SFCELV_LEV(JSEQP,1)) - PTH_ELV(IPTH,ILEV) 
    DFLW = MAX(DFLW,0._JPRB)
    IF( DFLW>1.E-5_JPRB )THEN
      DOUT_pr = D1PTHFLW_PRE(IPTH,ILEV) * PTH_WTH(IPTH,ILEV)**(-1.)
      D1PTHFLW(IPTH,ILEV) = PTH_WTH(IPTH,ILEV) * ( DOUT_pr + PGRV*DT*DFLW*DSLP ) &
             / ( 1._JPRB + PGRV*DT*PTH_MAN(ILEV)**2._JPRB * ABS(DOUT_pr)*DFLW**(-7._JPRB/3._JPRB) )
    ELSE
      D1PTHFLW(IPTH,ILEV) = 0._JPRB
    ENDIF
  END DO

END DO
!$OMP END PARALLEL DO

DO ILEV=1, NPTHLEV
  !$OMP PARALLEL DO SIMD
  DO IPTH=1, NPTHOUT
    D1PTHFLWSUM(IPTH)=D1PTHFLWSUM(IPTH)+D1PTHFLW(IPTH,ILEV)
  END DO
  !$OMP END PARALLEL DO SIMD
END DO

! limiter (v423)
!$OMP PARALLEL DO
DO IPTH=1, NPTHOUT  
  ISEQP=PTH_UPST(IPTH)
  JSEQP=PTH_DOWN(IPTH)
  IF( D1PTHFLWSUM(IPTH)/=0._JPRB )THEN
    RATE= 0.05_JPRB*MIN(D2STORGE(ISEQP,1),D2STORGE(JSEQP,1)) / ABS(D1PTHFLWSUM(IPTH)*DT)
    RATE= MIN(RATE, 1.0_JPRB )
    D1PTHFLW(IPTH,:) = D1PTHFLW(IPTH,:) * RATE
    D1PTHFLWSUM(IPTH)= D1PTHFLWSUM(IPTH) * RATE
  ENDIF
END DO
!$OMP END PARALLEL DO

END SUBROUTINE CMF_LEVEE_OPT_PTHOUT
!################################################################

END MODULE CMF_CTRL_LEVEE_MOD

