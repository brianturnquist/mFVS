!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! CR $Id$
! CR implementation of FINDAG (MOD12 + SP10), renamed FINDAG_CR. The CR
! BINDIMPL routine binds it to the dispatcher in dispatch/findag_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FINDAG_CR_MOD
  implicit none
  private
  public :: FINDAG_CR

contains

  subroutine FINDAG_CR(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX,HTMAX2,&
       &DEBUG)
    use FNDAG_MOD, only: FNDAG
    use GGCOM_MOD, only: BAU
    use PLOT_MOD, only: BA, SITEAR
    use CONTRL_MOD, only: JOSTND
    implicit none

    !  THIS ROUTINE FINDS EFFECTIVE TREE AGE BASED ON INPUT VARIABLE(S)
    !  CALLED FROM **COMCUP
    !  CALLED FROM **CRATET

    !ALLS **FNDAG

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    integer :: I,ISPC,ICLS
    real    :: BAUTBA,SITE,EFFAGE
    real    :: D1,D2,H,SITAGE,SITHT,AGMAX,HTMAX,HTMAX2
    real    :: RDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = AGMAX
    RDANUW = D2
    RDANUW = HTMAX
    RDANUW = HTMAX2
    RDANUW = SITHT

    ICLS = IFIX(D1+1.0)
    if (ICLS .gt.41) ICLS = 41
    BAUTBA = BAU(ICLS)/BA
    if (BAUTBA.lt.0.0)BAUTBA = 0.0
    SITE = SITEAR(ISPC)
    call FNDAG(I,EFFAGE,SITE,H,BAUTBA,ISPC,DEBUG)
    if (DEBUG)write(JOSTND,*)' IN FINDAG I,EFFAGE,SITE,H,',&
         &'BAUTBA,ISPC= ',I,EFFAGE,SITE,H,BAUTBA,ISPC
    SITAGE = EFFAGE
    if (SITAGE .le.0.0) SITAGE = 1.0

    return
  end subroutine FINDAG_CR

end module FINDAG_CR_MOD
