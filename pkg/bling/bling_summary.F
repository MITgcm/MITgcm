#include "BLING_OPTIONS.h"
#ifdef ALLOW_EXF
# include "EXF_OPTIONS.h"
#endif

CBOP
C     !ROUTINE: BLING_SUMMARY( myThid )

C     !INTERFACE:
      SUBROUTINE BLING_SUMMARY( myThid )

C     !DESCRIPTION: \bv
C     *========================================================*
C     | SUBROUTINE BLING_SUMMARY
C     | o Report a summary of pkg/bling parameters and settings
C     *========================================================*

C     !USES:
      IMPLICIT NONE

C     === Global variables ===
#include "SIZE.h"
#include "EEPARAMS.h"
#include "PARAMS.h"
#include "BLING_VARS.h"
#ifdef ALLOW_EXF
# include "EXF_PARAM.h"
# include "EXF_INTERP_SIZE.h"
# include "BLING_EXF.h"
#endif /* ALLOW_EXF */

C     !INPUT/OUTPUT PARAMETERS:
C     myThid    :: My Thread Id. number
      INTEGER myThid
CEOP

#ifdef ALLOW_BLING
C     !LOCAL VARIABLES:
C     msgBuf    :: Informational/error message buffer
C     errCount  :: error counter
C     iUnit     :: Work variable for IO unit number
      CHARACTER*(MAX_LEN_MBUF) msgBuf
      CHARACTER*1 blkLin
      INTEGER errCount
      INTEGER iUnit
#ifdef ALLOW_EXF
C     Local helper parameters that can be set in case we want to use
C       pkg/exf machinery for bling fields with bling_useEXF=T but useEXF=F
C.      (physical model not using pkg/exf)
      LOGICAL addBlkLn
      LOGICAL bling_useExfYearlyFields
#endif

      _BEGIN_MASTER(myThid)
      blkLin = ' '
      errCount = 0
      iUnit = standardMessageUnit

      CALL PRINT_MESSAGE( blkLin, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     & '// ======================================================='
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     & '// Package BLING configuration Summary >>> START <<<'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     & '// ======================================================='
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      CALL PRINT_MESSAGE( blkLin, iUnit, SQUEEZE_RIGHT, myThid )

C Record the solver to calculate pH and evaluate surface ocean pCO2
#ifdef CARBONCHEM_SOLVESAPHE
      IF ( selectPHsolver.GT.0 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Munhoven (2013) Solvesaphe for pH/pCO2'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectPHsolver.EQ.0 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Follows et al. (2006) for pH/pCO2'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ENDIF
#endif /* CARBONCHEM_SOLVESAPHE */

C Record which carbonate coefficients are used and which pH/pCO2 solver
#ifdef CARBONCHEM_SOLVESAPHE
      WRITE(msgBuf,'(A)')
     &  'Using Munhoven (2013) Solvesaphe carbon coefficients'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
C Munhoven (2013)'s "Solvesaphe" coefficients have several options:
      IF ( selectK1K2const.EQ.1 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Millero (1995)/Mehrbach K1 and K2 coefficients'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectK1K2const.EQ.2 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Roy et al. (1993) K1 and K2 coefficients'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectK1K2const.EQ.3 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Millero (1995) "consensus" K1 and K2 coefficients'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectK1K2const.EQ.4 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Luecker et al. (2000) K1 and K2 coefficients'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectK1K2const.EQ.5 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Millero et al. (2010) K1 and K2 coefficients'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectK1K2const.EQ.6 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Waters et al. (2014) K1 and K2 coefficients'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ENDIF
      IF ( selectHFconst.EQ.1 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Dickson and Riley (1979) KF coefficient'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectHFconst.EQ.2 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Perez and Fraga (1987) KF coefficient'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ENDIF
      IF ( selectBTconst.EQ.1 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Uppstrom (1974) BT estimation from salinity'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectBTconst.EQ.2 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Lee et al (2010) BT estimation from salinity'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ENDIF
      IF ( selectFTconst.EQ.1 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Riley (1965) FT estimation from salinity'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ELSEIF ( selectBTconst.EQ.2 ) THEN
        WRITE(msgBuf,'(A)')
     &  'Using Culkin (1965) FT estimation from salinity'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      ENDIF
#else /* CARBONCHEM_SOLVESAPHE */
C OCMIP2 Coefficients from S/R CARBON_COEFFS in CARBON_CHEM.F
      WRITE(msgBuf,'(A)')
     &  'Using Millero (1995)/Mehrbach K1 and K2 coefficients'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     &  'Using Dickson and Riley (1979) KF coefficient'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     &  'Using Uppstrom (1974) BT estimation from salinity'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     &  'Using Riley (1965) FT estimation from salinity'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
#endif /* CARBONCHEM_SOLVESAPHE */

#ifdef ALLOW_EXF
      IF ( bling_useEXF ) THEN
        bling_useExfYearlyFields = useExfYearlyFields
C--   Print general parameters:
        WRITE(msgBuf,'(A)') ' bling_useEXF general parameters:'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
        CALL PRINT_MESSAGE( blkLin, iUnit, SQUEEZE_RIGHT, myThid )
# ifdef USE_EXF_INTERPOLATION
        WRITE(msgBuf,'(A)')
     &  '// USE_EXF_INTERPOLATION:              defined'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
# else
          WRITE(msgBuf,'(A)')
     &  '// USE_EXF_INTERPOLATION:          NOT defined'
        CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
# endif
C--   For each data set used the summary prints the calendar data
C     and the corresponding file from which the data will be read.
      addBlkLn = .TRUE.

C--   bling wind speed
        IF ( bling_windFile .NE. ' ' ) THEN
          CALL EXF_FLD_SUMMARY( 'wind speed',
     I             bling_windFile, bling_windRepCycle,
     I             bling_windPeriod, bling_windStartTime,
     I             bling_useExfYearlyFields, addBlkLn, myThid )
# ifdef USE_EXF_INTERPOLATION
          CALL EXF_PRINT_INTERP( 'blingWind',
     I             bling_wind_lon0, bling_wind_lon_inc,
     I             bling_wind_lat0, bling_wind_lat_inc,
     I             bling_wind_nlon, bling_wind_nlat,
     I             bling_wind_interpMethod, myThid )
# endif
        ENDIF

C--   bling atmospheric pressure
        IF ( bling_apressFile .NE. ' ' ) THEN
          CALL EXF_FLD_SUMMARY( 'atmospheric pressure',
     I             bling_apressFile, bling_apressRepCycle,
     I             bling_apressPeriod, bling_apressStartTime,
     I             bling_useExfYearlyFields, addBlkLn, myThid )
# ifdef USE_EXF_INTERPOLATION
          CALL EXF_PRINT_INTERP( 'blingApress',
     I             bling_apress_lon0, bling_apress_lon_inc,
     I             bling_apress_lat0, bling_apress_lat_inc,
     I             bling_apress_nlon, bling_apress_nlat,
     I             bling_apress_interpMethod, myThid )
# endif
        ENDIF

C--   bling surface silica
        IF ( bling_silicaFile .NE. ' ' ) THEN
          CALL EXF_FLD_SUMMARY( 'surface silica',
     I             bling_silicaFile, bling_silicaRepCycle,
     I             bling_silicaPeriod, bling_silicaStartTime,
     I             bling_useExfYearlyFields, addBlkLn, myThid )
# ifdef USE_EXF_INTERPOLATION
          CALL EXF_PRINT_INTERP( 'blingSilica',
     I             bling_silica_lon0, bling_silica_lon_inc,
     I             bling_silica_lat0, bling_silica_lat_inc,
     I             bling_silica_nlon, bling_silica_nlat,
     I             bling_silica_interpMethod, myThid )
# endif
        ENDIF

C--   bling iron forcing
        IF ( bling_ironFile .NE. ' ' ) THEN
          CALL EXF_FLD_SUMMARY( 'aeolian iron flux',
     I             bling_ironFile, bling_ironRepCycle,
     I             bling_ironPeriod, bling_ironStartTime,
     I             bling_useExfYearlyFields, addBlkLn, myThid )
# ifdef USE_EXF_INTERPOLATION
          CALL EXF_PRINT_INTERP( 'InputFe',
     I             bling_iron_lon0, bling_iron_lon_inc,
     I             bling_iron_lat0, bling_iron_lat_inc,
     I             bling_iron_nlon, bling_iron_nlat,
     I             bling_iron_interpMethod, myThid )
# endif
      ENDIF

C--   bling atmospheric CO2 forcing
        IF ( bling_apco2File .NE. ' ' ) THEN
          CALL EXF_FLD_SUMMARY( 'atmospheric CO2',
     I             bling_apco2File, bling_apco2RepCycle,
     I             bling_apco2Period, bling_apco2StartTime,
     I             bling_useExfYearlyFields, addBlkLn, myThid)
# ifdef USE_EXF_INTERPOLATION
          CALL EXF_PRINT_INTERP( 'blingAtmosCO2',
     I             bling_apco2_lon0, bling_apco2_lon_inc,
     I             bling_apco2_lat0, bling_apco2_lat_inc,
     I             bling_apco2_nlon, bling_apco2_nlat,
     I             bling_apco2_interpMethod, myThid )
# endif
        ENDIF

C--  bling sea ice forcing
        IF ( bling_iceFile .NE. ' ' ) THEN
          CALL EXF_FLD_SUMMARY( 'sea ice fraction',
     I             bling_iceFile, bling_iceRepCycle,
     I             bling_icePeriod, bling_iceStartTime,
     I             bling_useExfYearlyFields, addBlkLn, myThid )
# ifdef USE_EXF_INTERPOLATION
          CALL EXF_PRINT_INTERP( 'blingIce',
     I             bling_ice_lon0, bling_ice_lon_inc,
     I             bling_ice_lat0, bling_ice_lat_inc,
     I             bling_ice_nlon, bling_ice_nlat,
     I             bling_ice_interpMethod, myThid )
# endif
        ENDIF

C bling_useEXF
      ENDIF
#endif /* ALLOW_EXF */

      IF ( errCount.GE.1 ) THEN
        WRITE(msgBuf,'(A,I3,A)')
     &       'BLING_SUMMARY: detected', errCount,' fatal error(s)'
        CALL PRINT_ERROR( msgBuf, myThid )
        CALL ALL_PROC_DIE( 0 )
        STOP 'ABNORMAL END: S/R BLING_SUMMARY'
      ENDIF

      CALL PRINT_MESSAGE( blkLin, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     & '// ======================================================='
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     & '// Package BLING configuration Summary   >>> END <<<'
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      WRITE(msgBuf,'(A)')
     & '// ======================================================='
      CALL PRINT_MESSAGE( msgBuf, iUnit, SQUEEZE_RIGHT, myThid )
      CALL PRINT_MESSAGE( blkLin, iUnit, SQUEEZE_RIGHT, myThid )

      _END_MASTER(myThid)

#endif /* ALLOW_BLING */

      RETURN
      END
