!=========================================!
!   Compute stand mean annual increment   !
!=========================================!
! IE $Id$
! IE implementation of MAICAL (MOD12 + SP10), renamed MAICAL_IE. The IE
! BINDIMPL routine binds it to the dispatcher in dispatch/maical_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module MAICAL_IE_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_IE
  implicit none
  private
  public :: MAICAL_IE

contains

  subroutine MAICAL_IE
    use ADJMAI_MOD, only: ADJMAI
    use DBCHK_MOD, only: DBCHK
    use PLOT_MOD, only: ISISP, RMAI, SITEAR
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !  THIS SUBROUTINE CALCULATES THE MAI FOR THE STAND. IT IS CALLED
    !  FROM CRATET.

    ! Common blocks
    include 'PRGPRM.f90'


    ! Variables
    logical :: DEBUG
    integer :: ISPNUM(MAXSP),ISICD,IERR
    real    :: SSSI

    !  INITIALIZE INTERNAL VARIABLES:

    data ISPNUM(1:MAXSP_TABLE)/119,073,202,017,263,242,108,093,019,122,264,&
         &101,101,101,101,101,101,746,740,746,375,998,&
         &101/

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'MAICAL',6,ICYC)

    if (DEBUG) write(JOSTND,3)ICYC,ISISP,SITEAR(ISISP)
    3 format(' ENTERING SUBROUTINE MAICAL  CYCLE =',I5,1X,I3,&
         &F6.2)

    !   RMAI IS FUNCTION TO CALCULATE ADJUSTED MAI.

    if (ISISP .eq.0) ISISP = 3
    SSSI = SITEAR(ISISP)
    if (SSSI .eq.0.) SSSI = 140.
    ISICD = ISPNUM(ISISP)
    RMAI = ADJMAI(ISICD,SSSI,10.0,IERR)
    if (RMAI .gt.128.0)RMAI = 128.0
    if (DEBUG) write(JOSTND,10)ICYC,RMAI
    10 format(' LEAVING SUBROUTINE MAICAL  CYCLE =',I5,5X,'RMAI =',F10.3)

    return
  end subroutine MAICAL_IE

end module MAICAL_IE_MOD
