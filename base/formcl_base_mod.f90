!=================================!
!   Compute volume form factors   !
!=================================!
! BASE $Id$
! AK, CI, CR, CS, EM, KT, LS, NE, ON, SN, TT, UT, WS implementation of FORMCL
! (MOD12 + SP10), renamed FORMCL_BASE. Each of these variants' BINDIMPL
! routine binds it to the dispatcher in dispatch/formcl_mod.f90 when the
! program is loaded; callers use the dispatcher. The bodies are unchanged.
module FORMCL_BASE_MOD
  implicit none
  private
  public :: FORMCL_BASE

contains

  subroutine FORMCL_BASE(ISPC,IFOR,D,FC)
    use CONTRL_MOD, only: FRMCLS
    implicit none

    ! THIS PROGRAM CALCULATES FORM FACTORS FOR CALCULATING CUBIC AND
    ! BOARD FOOT VOLUMES.

    ! THIS IS THE VANILLA VERSION FOR USE IN VARIANTS THAT DON'T USE
    ! FORM CLASS, OR ONLY SET DEFAULT FORM CLASSES BY SPECIES.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IFOR,ISPC
    real    :: FC,D
    real    :: RDANUW
    integer :: IDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = D
    IDANUW = IFOR

    !  LOAD FORM CLASS VALUE

    FC = FRMCLS(ISPC)

    return
  end subroutine FORMCL_BASE

end module FORMCL_BASE_MOD
