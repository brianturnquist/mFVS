!================!
!   rd : rdowi   !
!================!
! RD $Id$
! Checked home of RDOWI (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; rd/rdowi.f90 keeps the legacy
! external procedure.
module RDOWI_MOD
  implicit none
  private
  public :: RDOWI

contains

  subroutine RDOWI
    use VARCFG_MOD, only: CFG_MAXSP
    use RDCOM_MOD, only: IRTSPC, ROWIBP
    implicit none

    !  Purpose :
    !     Windthrow model subroutine.  This subroutine is used to
    !     normalize the array that holds the relative susceptibility
    !     to windthrow for each tree species.

    !  Called By :
    !     RDOAGM  [ROOT DISEASE]

    !  Local Variables :
    !     ISPI   - INT
    !              Counter used to loop through the tree species.
    !              Used as index to species arrays.
    !     SUM    - REAL
    !              Sum of all tree species susceptibilites to windthrow.

    !  Common Block Variables Used :
    !     IRTSPC - (RDCOM)   (I)
    !     MAXSP  - (PRGPRM)  (I)
    !     ROWIBP - (RDCOM)   (I/O)

    !  Revision History :
    !     06/12/96 - Matthew K. Thompson
    !                Removed the entry point RDOWIN and put it into its
    !                own subroutine.
    !   08/29/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    !.... Parameter include files.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    !.... Common include files.


    ! Variables
    integer :: ISPI
    real    :: SUMX

    !.... Normalize relative susceptability to windthrow

    SUMX = 0.0
    do ISPI = 1,CFG_MAXSP
       SUMX = SUMX + ROWIBP(IRTSPC(ISPI),1)
       10 continue
    end do

    do ISPI = 1,CFG_MAXSP
       ROWIBP(IRTSPC(ISPI),2) = ROWIBP(IRTSPC(ISPI),1) / SUMX
       20 continue
    end do

    return
  end subroutine RDOWI

end module RDOWI_MOD
