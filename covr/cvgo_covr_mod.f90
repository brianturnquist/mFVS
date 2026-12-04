!=================!
!   covr : cvgo   !
!=================!
! COVR $Id$
! AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of CVGO (SP08 + MOD14), renamed CVGO_COVR. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/excov_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CVGO_COVR_MOD
  implicit none
  private
  public :: CVGO_COVR

contains

  subroutine CVGO_COVR (LCVATV)
    use OPSTUS_MOD, only: OPSTUS, OPEVAC
    use CVCOM_MOD, only: LCOV
    implicit none

    !     FIND OUT IF THE COVER/BROWSE MODELS WILL BE ROUTINELY
    !     CALLED DURING THE PROJECTION.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'

    ! Variables
    logical :: LCVATV
    integer :: NPRMS,KODE,ISTAT,IDT,NTIMES

    !     IF LCOV IS TRUE, THEN LCVATV MUST ALSO BE TRUE.

    LCVATV = LCOV
    if (LCVATV) return

    !     FIND OUT IF THE "COVER" ACTIVITY IS IN THE ACTIVITY SCHEDULE
    !     OR IF IT IS SET UP TO BE SCHEDULED AFTER AN EVENT IS SPECIFIED.

    NPRMS = 1
    call OPSTUS (900,0,29999,1,NTIMES,IDT,NPRMS,ISTAT,KODE)
    LCVATV = NTIMES.gt.0
    if (LCVATV) return
    call OPEVAC (900,NTIMES)
    LCVATV = NTIMES.gt.0
    return
  end subroutine CVGO_COVR

end module CVGO_COVR_MOD
