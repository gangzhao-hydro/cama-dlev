MODULE CMF_DRV_CONTROL_MOD
!==========================================================
!* PURPOSE: Initialize/Finalize CaMa-Flood Model 
!
!* CONTAINS:
! -- CMF_DRV_INPUT    : Set namelist & logfile
! -- CMF_DRV_INIT     : Initialize        CaMa-Flood
! -- CMF_DRV_END      : Finalize          CaMa-Flood
! -- CMF_DRV_AFTER_DAILY_FORCING : (NEW) Daily hook to refresh dynamic levee heights
!
! (C) D.Yamazaki & E. Dutra  (U-Tokyo/FCUL)  Aug 2019
! Modifications: I. Ayan-Miguez (BSC) Apr 2023: Added LECMF2LAKEC switch
! Dynamic levee daily hook: 2025
!
! Licensed under the Apache License, Version 2.0 (the "License");
!   You may not use this file except in compliance with the License.
!   You may obtain a copy of the License at: http://www.apache.org/licenses/LICENSE-2.0
!
! Unless required by applicable law or agreed to in writing, software distributed under the License is 
!  distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. 
! See the License for the specific language governing permissions and limitations under the License.
!==========================================================
!** shared variables in module
USE PARKIND1,                ONLY: JPIM, JPRB, JPRM
USE YOS_CMF_INPUT,           ONLY: LOGNAM
USE YOS_CMF_MAP,             ONLY: REGIONALL, REGIONTHIS
IMPLICIT NONE
!** local variables
SAVE
REAL(KIND=JPRB)                 :: ZTT0, ZTT1, ZTT2   ! Time elapsed related 
!==========================================================
CONTAINS
!####################################################################
! -- CMF_DRV_INPUT    : Set namelist & logfile
! -- CMF_DRV_INIT     : Initialize        CaMa-Flood
! -- CMF_DRV_END      : Finalize          CaMa-Flood
! -- CMF_DRV_AFTER_DAILY_FORCING : Daily hook to refresh dynamic levee heights
!####################################################################

SUBROUTINE CMF_DRV_INPUT
! Read setting from namelist ("input_flood.nam" as default)
! -- Called from CMF_DRV_INIT
USE YOS_CMF_INPUT,           ONLY: LLOGOUT, LOGNAM, CLOGOUT, CSETFILE, LSEALEV
USE YOS_CMF_INPUT,           ONLY: LDAMOUT, LLEVEE, LOUTPUT, LTRACE
USE CMF_CTRL_NMLIST_MOD,     ONLY: CMF_CONFIG_NMLIST, CMF_CONFIG_CHECK
USE CMF_CTRL_TIME_MOD,       ONLY: CMF_TIME_NMLIST
USE CMF_CTRL_FORCING_MOD,    ONLY: CMF_FORCING_NMLIST
USE CMF_CTRL_BOUNDARY_MOD,   ONLY: CMF_BOUNDARY_NMLIST
USE CMF_CTRL_RESTART_MOD,    ONLY: CMF_RESTART_NMLIST
USE CMF_CTRL_DAMOUT_MOD,     ONLY: CMF_DAMOUT_NMLIST
USE CMF_CTRL_LEVEE_MOD,      ONLY: CMF_LEVEE_NMLIST
USE CMF_CTRL_TRACER_MOD,     ONLY: CMF_TRACER_NMLIST
USE CMF_CTRL_OUTPUT_MOD,     ONLY: CMF_OUTPUT_NMLIST
USE CMF_CTRL_MAPS_MOD,       ONLY: CMF_MAPS_NMLIST
USE CMF_UTILS_MOD,           ONLY: INQUIRE_FID
#ifdef sediment
USE YOS_CMF_INPUT,           ONLY: LSEDOUT
USE cmf_ctrl_sed_mod,        ONLY: cmf_sed_nmlist
#endif
IMPLICIT NONE
!* local
CHARACTER(LEN=8)              :: CREG                 !! 
!================================================

!*** 0a. Set log file & namelist
IF (REGIONALL>=2 )then 
  WRITE(CREG,'(I0)') REGIONTHIS
  CLOGOUT=TRIM(CLOGOUT)//'-'//TRIM(CREG)
ENDIF

IF( LLOGOUT )THEN
  LOGNAM=INQUIRE_FID()
  OPEN(LOGNAM,FILE=CLOGOUT,FORM='FORMATTED')  
ELSE
  LOGNAM=6
  CLOGOUT="NONE"
ENDIF

WRITE(LOGNAM,*) ""
WRITE(LOGNAM,*) "!******************************"
WRITE(LOGNAM,*) "CMF::DRV_INPUT: log file:            ", TRIM(CLOGOUT), LOGNAM
WRITE(LOGNAM,*) "CMF::DRV_INPUT: input namelist:      ", TRIM(CSETFILE)

!*** 1. CaMa-Flood configulation namelist
CALL CMF_CONFIG_NMLIST
CALL CMF_TIME_NMLIST
CALL CMF_MAPS_NMLIST

!*** 2. read namelist for each module
CALL CMF_FORCING_NMLIST
IF( LSEALEV )THEN
  CALL CMF_BOUNDARY_NMLIST
ENDIF
CALL CMF_RESTART_NMLIST
IF( LDAMOUT )THEN
  CALL CMF_DAMOUT_NMLIST
ENDIF
IF( LLEVEE )THEN
  CALL CMF_LEVEE_NMLIST
ENDIF
IF( LOUTPUT )THEN
  CALL CMF_OUTPUT_NMLIST
ENDIF
IF( LTRACE )THEN
  CALL CMF_TRACER_NMLIST
ENDIF
#ifdef sediment
IF( LSEDOUT )THEN
  CALL cmf_sed_nmlist
ENDIF
#endif

WRITE(LOGNAM,*) "CMF::DRV_INPUT: end reading namelist"

!*** 3. check configulation conflicts
CALL CMF_CONFIG_CHECK

WRITE(LOGNAM,*) "CMF::DRV_INPUT: finished"
WRITE(LOGNAM,*) "******************************!"
WRITE(LOGNAM,*) ""

END SUBROUTINE CMF_DRV_INPUT
!####################################################################


SUBROUTINE CMF_DRV_INIT(LECMF2LAKEC)
! Initialize CaMa-Flood
! -- Called from CMF_DRV_INIT
USE YOS_CMF_INPUT,           ONLY: LRESTART, LSTOONLY, LOUTPUT, LSEALEV, LDAMOUT, LLEVEE, LTRACE, LOUTINI
! init routines
USE CMF_CTRL_TIME_MOD,       ONLY: CMF_TIME_INIT
USE CMF_CTRL_MAPS_MOD,       ONLY: CMF_RIVMAP_INIT,  CMF_TOPO_INIT
USE CMF_CTRL_VARS_MOD,       ONLY: CMF_PROG_INIT,    CMF_DIAG_INIT
USE CMF_CTRL_FORCING_MOD,    ONLY: CMF_FORCING_INIT
USE CMF_CTRL_BOUNDARY_MOD,   ONLY: CMF_BOUNDARY_INIT
USE CMF_CTRL_OUTPUT_MOD,     ONLY: CMF_OUTPUT_INIT,  CMF_OUTPUT_WRITE
USE CMF_CTRL_RESTART_MOD,    ONLY: CMF_RESTART_INIT
USE CMF_CTRL_DAMOUT_MOD,     ONLY: CMF_DAMOUT_INIT
USE CMF_CTRL_LEVEE_MOD,      ONLY: CMF_LEVEE_INIT
USE CMF_CTRL_TRACER_MOD,     ONLY: CMF_TRACER_INIT, CMF_TRACER_OUTPUT_INIT, CMF_TRACER_RESTART_INIT
#ifdef sediment
USE YOS_CMF_INPUT,           ONLY: LSEDOUT
USE cmf_ctrl_sed_mod,        ONLY: cmf_sed_init
#endif
! import
USE CMF_CTRL_PHYSICS_MOD,    ONLY: CMF_PHYSICS_FLDSTG
USE CMF_OPT_OUTFLW_MOD,      ONLY: CMF_CALC_OUTPRE
USE CMF_UTILS_MOD,           ONLY: INQUIRE_FID
!$ USE OMP_LIB    
IMPLICIT NONE

INTEGER(KIND=JPIM),OPTIONAL,INTENT(IN)  :: LECMF2LAKEC

!================================================
WRITE(LOGNAM,*) ""
WRITE(LOGNAM,*) "!******************************!"
WRITE(LOGNAM,*) "CMF::DRV_INIT: initialization start"

CALL CPU_TIME(ZTT0)
!$ ZTT0=REAL(OMP_GET_WTIME(),KIND=JPRB)

WRITE(LOGNAM,*) "CMF::DRV_INIT: (1) Set Time"
CALL CMF_TIME_INIT

WRITE(LOGNAM,*) "CMF::DRV_INIT: (2) Set River Map & Topography"
CALL CMF_RIVMAP_INIT
CALL CMF_TOPO_INIT

IF( LLEVEE )THEN
  CALL CMF_LEVEE_INIT
ENDIF

WRITE(LOGNAM,*) "CMF::DRV_INIT: (3) Set output & forcing modules"
IF( LOUTPUT )THEN
  CALL CMF_OUTPUT_INIT
ENDIF

IF(PRESENT(LECMF2LAKEC)) THEN
  CALL CMF_FORCING_INIT(LECMF2LAKEC)
ELSE
  CALL CMF_FORCING_INIT()
ENDIF

IF( LSEALEV )THEN
  CALL CMF_BOUNDARY_INIT
ENDIF

WRITE(LOGNAM,*) "CMF::DRV_INIT: (4) Allocate prog&diag vars & initialize"
CALL CMF_PROG_INIT
CALL CMF_DIAG_INIT

CALL CMF_PHYSICS_FLDSTG

IF( LRESTART )THEN
  CALL CMF_RESTART_INIT
ENDIF

IF( LDAMOUT )THEN
  CALL CMF_DAMOUT_INIT
ENDIF

IF( LTRACE )THEN
  CALL CMF_TRACER_INIT
  IF( LOUTPUT ) CALL CMF_TRACER_OUTPUT_INIT
  IF( LRESTART) CALL CMF_TRACER_RESTART_INIT
ENDIF

#ifdef sediment
IF( LSEDOUT )THEN
  CALL cmf_sed_init
ENDIF
#endif

IF( LRESTART .AND. LSTOONLY )THEN
  WRITE(LOGNAM,*) "CMF::DRV_INIT: (5a) set flood stage at initial condition"
  CALL CMF_PHYSICS_FLDSTG
  CALL CMF_CALC_OUTPRE
ENDIF

IF ( LOUTINI .AND. LOUTPUT ) THEN
  WRITE(LOGNAM,*) "CMF::DRV_INIT: (5b) write initial condition"
  CALL CMF_OUTPUT_WRITE
ENDIF

CALL CPU_TIME(ZTT1)
!$ ZTT1=REAL(OMP_GET_WTIME(),KIND=JPRB)

WRITE(LOGNAM,*) "CMF::DRV_INIT: initialization finished:"
WRITE(LOGNAM,*) "Elapsed cpu time (Init)", ZTT1-ZTT0,"Seconds"
WRITE(LOGNAM,*) "CMF::DRV_INIT: end"
WRITE(LOGNAM,*) "***********************************"

END SUBROUTINE CMF_DRV_INIT
!####################################################################


SUBROUTINE CMF_DRV_END
! Finalize CaMa-Flood
USE YOS_CMF_INPUT,           ONLY: LOUTPUT, LSEALEV, LTRACE
USE CMF_CTRL_OUTPUT_MOD,     ONLY: CMF_OUTPUT_END
USE CMF_CTRL_FORCING_MOD,    ONLY: CMF_FORCING_END
USE CMF_CTRL_BOUNDARY_MOD,   ONLY: CMF_BOUNDARY_END
USE CMF_CTRL_TRACER_MOD,     ONLY: CMF_TRACER_OUTPUT_END
#ifdef sediment
USE YOS_CMF_INPUT,           ONLY: LSEDOUT
USE cmf_ctrl_sedout_mod,     ONLY: sediment_output_end
#endif
!$ USE OMP_LIB    
IMPLICIT NONE 
!==========================================================
WRITE(LOGNAM,*) ""
WRITE(LOGNAM,*) "!******************************!"
WRITE(LOGNAM,*) "CMF::DRV_END: finalize forcing & output modules"
CALL CMF_FORCING_END
IF( LOUTPUT )THEN
  CALL CMF_OUTPUT_END
  IF( LTRACE ) CALL CMF_TRACER_OUTPUT_END
#ifdef sediment
  IF( LSEDOUT ) call sediment_output_end
#endif
ENDIF
IF( LSEALEV ) THEN
  CALL CMF_BOUNDARY_END
ENDIF

CALL CPU_TIME(ZTT2)
!$ ZTT2=REAL(OMP_GET_WTIME(),KIND=JPRB)
WRITE(LOGNAM,*) "CMF::DRV_END: simulation finished in:",ZTT2-ZTT0,' Seconds'

WRITE(LOGNAM,*) "CMF::DRV_END: close logfile"
WRITE(LOGNAM,*) "CMF::===== CALCULATION END ====="
CLOSE(LOGNAM)

END SUBROUTINE CMF_DRV_END
!####################################################################


!====================================================================
! NEW: call this **right after** you update daily forcing in your loop
!====================================================================
SUBROUTINE CMF_DRV_AFTER_DAILY_FORCING(year, doy)
USE YOS_CMF_INPUT,      ONLY: LLEVEE, LEVHGT_MODE
USE CMF_CTRL_LEVEE_MOD, ONLY: LEVEE_UPDATE_DAILY
IMPLICIT NONE
INTEGER, INTENT(IN) :: year, doy

IF ( LLEVEE .AND. LEVHGT_MODE==1 ) THEN
  CALL LEVEE_UPDATE_DAILY(year, doy)
END IF

END SUBROUTINE CMF_DRV_AFTER_DAILY_FORCING
!====================================================================

END MODULE CMF_DRV_CONTROL_MOD
