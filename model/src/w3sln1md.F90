#include "w3macros.h"
!/ ------------------------------------------------------------------- /
MODULE W3SLN1MD
  !/
  !/                  +-----------------------------------+
  !/                  | WAVEWATCH III           NOAA/NCEP |
  !/                  |           H. L. Tolman            |
  !/                  |                        FORTRAN 90 |
  !/                  | Last update :         08-Dec-2026 |
  !/                  +-----------------------------------+
  !/
  !/    23-Jun-2006 : Origination.                        ( version 3.09 )
  !/    29-May-2009 : Preparing distribution version.     ( version 3.14 )
  !/    08-Dec-2026 : No division by zero for USTAR = 0.  ( version 7.14 )
  !/
  !/    Copyright 2009 National Weather Service (NWS),
  !/       National Oceanic and Atmospheric Administration.  All rights
  !/       reserved.  WAVEWATCH III is a trademark of the NWS.
  !/       No unauthorized use without permission.
  !/
  !  1. Purpose :
  !
  !     Linear wind input according to Cavaleri and Melanotte-Rizzoli
  !     (1982) filtered for low frequencies according to Tolman (1992).
  !
  !  2. Variables and types :
  !
  !  3. Subroutines and functions :
  !
  !      Name      Type  Scope    Description
  !     ----------------------------------------------------------------
  !      W3SLN1    Subr. Public   User supplied linear input.
  !     ----------------------------------------------------------------
  !
  !  4. Subroutines and functions used :
  !
  !      Name      Type  Module   Description
  !     ----------------------------------------------------------------
  !      STRACE    Subr. W3SERVMD Subroutine tracing.
  !     ----------------------------------------------------------------
  !
  !  5. Remarks :
  !
  !  6. Switches :
  !
  !     !/S  Enable subroutine tracing.
  !     !/T  Test output.
  !
  !  7. Source code :
  !/
  !/ ------------------------------------------------------------------- /
  !/
  PUBLIC
  !/
CONTAINS
  !/ ------------------------------------------------------------------- /
  SUBROUTINE W3SLN1 (K, FHIGH, USTAR, USDIR, S)
    !/
    !/                  +-----------------------------------+
    !/                  | WAVEWATCH III           NOAA/NCEP |
    !/                  |           H. L. Tolman            |
    !/                  |                        FORTRAN 90 |
    !/                  | Last update :         08-Dec-2026 |
    !/                  +-----------------------------------+
    !/
    !/    23-Jun-2006 : Origination.                        ( version 3.09 )
    !/    08-Dec-2026 : No division by zero for USTAR = 0.  ( version 7.14 )
    !/
    !  1. Purpose :
    !
    !     Linear wind input according to Cavaleri and Melanotte-Rizzoli
    !     (1982) filtered for low frequencies according to Tolman (1992).
    !
    !  2. Method :
    !
    !     The expression of Cavaleri and Melanotte-Rizzoli, converted to
    !     action spectra defined in terms of wavenumber and direction
    !     becomes
    !
    !                       -1       /     /                \ \ 4
    !       Sln  = SLNC1 * k   * max | 0., | U* cos(Dtheta) | |        (1)
    !                                \     \                / /
    !
    !                             2     -2
    !              SLNC1 = 80 RHOr  GRAV   FILT                        (2)
    !
    !     Where :
    !
    !        RHOr     Density of air dev. by density of water.
    !        U*       Wind friction velocity.
    !        Dtheta   Difference in wind and wave direction.
    !        FILT     Filter based on PM and cut-off frequencies.
    !
    !  3. Parameters :
    !
    !     Parameter list
    !     ----------------------------------------------------------------
    !       K       R.A.  I   Wavenumber for entire spectrum.
    !       FHIGH   R.A.  I   Cut-off frequency in integration (rad/s)
    !       USTAR   Real  I   Friction velocity.
    !       USDIR   Real  I   Direction of USTAR.
    !       S       R.A.  O   Source term.
    !     ----------------------------------------------------------------
    !                         *) Stored as 1-D array with dimension NTH*NK
    !
    !  4. Subroutines used :
    !
    !      Name      Type  Module   Description
    !     ----------------------------------------------------------------
    !      STRACE    Subr. W3SERVMD Subroutine tracing.
    !     ----------------------------------------------------------------
    !
    !  5. Called by :
    !
    !      Name      Type  Module   Description
    !     ----------------------------------------------------------------
    !      W3SRCE    Subr. W3SRCEMD Source term integration.
    !      W3EXPO    Subr.   N/A    Point output post-processor.
    !      GXEXPO    Subr.   N/A    GrADS point output post-processor.
    !     ----------------------------------------------------------------
    !
    !  6. Error messages :
    !
    !       None.
    !
    !  7. Remarks :
    !
    !     - USTAR is limited to USTMIN = 1.E-6 m/s in the Pierson-Moskowitz
    !       part FF1 of the filter frequency only, to avoid a division by
    !       zero (a floating point exception in debug builds) for
    !       USTAR = 0. The amplitude FAC uses the actual USTAR, so that
    !       the source term remains zero for USTAR = 0. As FF2 <= SIG(NK),
    !       the filter frequency is 2*SIG(NK) for all USTAR < USTMIN as
    !       before, provided that USTMIN <= FSPM*GRAV/(56*SIG(NK)) (about
    !       2.8E-3 m/s for FSPM = 1 and SIG(NK) for 10 Hz). Results are
    !       therefore unchanged.
    !
    !  8. Structure :
    !
    !     See source code.
    !
    !  9. Switches :
    !
    !     !/S  Enable subroutine tracing.
    !     !/T  Test output.
    !
    ! 10. Source code :
    !
    !/ ------------------------------------------------------------------- /
    USE CONSTANTS
    USE W3GDATMD, ONLY: NTH, NK, ECOS, ESIN, SIG, SLNC1, FSPM, FSHF
    USE W3ODATMD, ONLY: NDSE, NDST
#ifdef W3_S
    USE W3SERVMD, ONLY: STRACE
#endif
    !/
    IMPLICIT NONE
    !/
    !/ ------------------------------------------------------------------- /
    !/ Parameter list
    !/
    REAL, INTENT(IN)        :: K(NK), FHIGH, USTAR, USDIR
    REAL, INTENT(OUT)       :: S(NTH,NK)
    !/
    !/ ------------------------------------------------------------------- /
    !/ Local parameters
    !/
    INTEGER                 :: ITH, IK
    REAL, PARAMETER         :: USTMIN = 1.E-6
#ifdef W3_S
    INTEGER, SAVE           :: IENT = 0
#endif
    REAL                    :: COSU, SINU, DIRF(NTH), FAC, FF1, FF2, &
         FFILT, RFR, WNF(NK)
    !/
    !/ ------------------------------------------------------------------- /
    !/
#ifdef W3_S
    CALL STRACE (IENT, 'W3SLN1')
#endif
    !
    ! 1.  Set up factors ------------------------------------------------- *
    !
#ifdef W3_T
    WRITE (NDST,900) USTAR, USDIR*RADE
#endif
    !
    COSU   = COS(USDIR)
    SINU   = SIN(USDIR)
    !
    DO ITH=1, NTH
      DIRF(ITH) = MAX ( 0. , (ECOS(ITH)*COSU+ESIN(ITH)*SINU) )**4
    END DO
    !
    FAC    = SLNC1 * USTAR**4
    FF1    = FSPM * GRAV/(28.*MAX(USTMIN,USTAR))
    FF2    = FSHF * MIN(SIG(NK),FHIGH)
    FFILT  = MIN ( MAX(FF1,FF2) , 2.*SIG(NK) )
    DO IK=1, NK
      RFR    = SIG(IK) / FFILT
      IF ( RFR .LT. 0.5 ) THEN
        WNF(IK) = 0.
      ELSE
        WNF(IK) = FAC / K(IK) * EXP(-RFR**(-4))
      END IF
    END DO
    !
    ! 2.  Compose source term -------------------------------------------- *
    !
    DO IK=1, NK
      S(:,IK) = WNF(IK) * DIRF(:)
    END DO
    !
    RETURN
    !
    ! Formats
    !
#ifdef W3_T
900 FORMAT ( ' TEST W3SLN1 : USTAR, DIR :',F6.3, F6.1)
#endif
    !/
    !/ End of W3SLN1 ----------------------------------------------------- /
    !/
  END SUBROUTINE W3SLN1
  !/
  !/ End of module INSLN1MD -------------------------------------------- /
  !/
END MODULE W3SLN1MD
