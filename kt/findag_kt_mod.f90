!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! KT $Id$
! KT implementation of FINDAG (MOD12 + SP10), renamed FINDAG_KT. The KT
! BINDIMPL routine binds it to the dispatcher in dispatch/findag_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FINDAG_KT_MOD
  implicit none
  private
  public :: FINDAG_KT

contains

  subroutine FINDAG_KT(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2,&
       &DEBUG)
    use CONTRL_MOD, only: JOSTND
    implicit none

    !  IN THE NI VARIANT, FINDAG IS A DUMMY ROUTINE THAT RETURNS WITHOUT
    !  EXECUTING ANY COMPUTATIONS.  IN OTHER VARIANTS THIS ROUTINE
    !  MAY SET EFFECTIVE TREE AGE BASED ON INPUT VARIABLE(S)
    !  SUCH AS TREE HEIGHT.
    !  CALLED FROM **COMCUP
    !  CALLED FROM **CRATET

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    integer :: I,ISPC
    real    :: D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX1,HTMAX2
    real    :: RDANUW
    integer :: IDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = AGMAX
    RDANUW = D1
    RDANUW = D2
    RDANUW = H
    RDANUW = HTMAX1
    RDANUW = HTMAX2
    IDANUW = ISPC

    if (DEBUG)write(JOSTND,50)I,SITAGE,SITHT
    50 format(' LEAVING SUBROUTINE FINDAG  I,SITAGE,SITHT =',I5,2F10.3)

    return
  end subroutine FINDAG_KT
    !**END OF CODE SEGMENT

end module FINDAG_KT_MOD
