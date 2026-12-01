!===============================!
!   Compute board foot volume   !
!===============================!
! EM $Id$
! BM, EC, EM, TT implementation of LOGS (MOD12 + SP10), renamed LOGS_EM. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/logs_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module LOGS_EM_MOD
  implicit none
  private
  public :: LOGS_EM

contains

  subroutine LOGS_EM(DBH,HT,IBCD,BDMIN,ISP,STMP,BV)
    implicit none

    !  REGION 5 BOARD FOOT VOLUME MODELS.
    !  BY K.STUMPF, ADAPTED BY B.KRUMLAND, P.J.DAUGHERTY
    !  NOT FOR USE IN REGION 1, SO JUST SET BV TO ZERO AND RETURN

    ! Variables
    real    :: DBH,HT,BDMIN,STMP,BV
    integer :: IBCD,ISP
    real    :: RDANUW
    integer :: IDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = BDMIN
    RDANUW = DBH
    RDANUW = HT
    IDANUW = IBCD
    IDANUW = ISP
    RDANUW = STMP

    BV = 0.
    return
  end subroutine LOGS_EM

end module LOGS_EM_MOD
