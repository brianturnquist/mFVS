!===================================!
!   Realign species order indices   !
!===================================!
! BASE $Id$
! Checked home of SPESRT (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/spesrt.f90 keeps the legacy
! external procedure.
module SPESRT_MOD
  implicit none
  private
  public :: SPESRT

contains

  subroutine SPESRT
    use VARCFG_MOD, only: CFG_MAXSP
    use LNKCHN_MOD, only: LNKCHN
    use SETUP_MOD, only: SETUP
    use CONTRL_MOD, only: IREC1, ITRN, NUMSP, IBEGIN, IREF, ISCT, KOUNT
    implicit none

    !     REALIGNS THE SPECIES-ORDER SORT AFTER THE TREE LIST HAS
    !     BEEN COMPRESSED AND/OR TREES HAVE BEEN ADDED VIA THE
    !     REGENERATION ESTABLISHMENT SUBMODEL.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I

    !     INITIALIZE VARIABLES

    NUMSP = 0
    do I = 1,CFG_MAXSP
       ISCT(I,1) = 0
       ISCT(I,2) = 0
       IBEGIN(I) = 0
       IREF(I) = 0
       KOUNT(I) = 0
    end do
    if (IREC1.eq.0) then
       ITRN = 0
    else

       !        SET UP INDEX POINTERS FOR CHAIN SORTING.

       !        ESTABLISH A LINK IN THE CHAIN SORT FOR ALL LIVE TREES.

       do I = 1,IREC1
          call LNKCHN (I)
       end do

       !        SET UP THE POINTERS TO THE SPECIES-ORDER SORT; IND1 AND ISCT.

       call SETUP
    end if

    return
  end subroutine SPESRT

end module SPESRT_MOD
