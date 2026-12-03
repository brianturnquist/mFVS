!==============================================!
!   Provide vegetation cover extension stubs   !
!==============================================!
! BASE $Id$
! Stubs of the cover extension for BC, CS, LS, NE, ON and SN, which do not link
! it (SP08 + MOD14). EXCOV's ENTRY points CVINIT, CVIN, CVGO, CVCNOP, CVBROW,
! CVOUT, CVKEY, CVGET and CVPUT are renamed CVINIT_STUB, CVIN_STUB, CVGO_STUB,
! CVCNOP_STUB, CVBROW_STUB, CVOUT_STUB, CVKEY_STUB, CVGET_STUB and CVPUT_STUB.
! Each of these variants' BINDIMPL routine binds them to the dispatcher in
! dispatch/excov_mod.f90 when the program is loaded; callers use the
! dispatcher. The stub bodies are unchanged, except that XDUM, the restart
! buffer of CVGET and CVPUT, is declared WK3(MAXTRE) as in the real routines,
! which needs PRGPRM. EXCOV and CVACTV keep their names: base/excov.f90 keeps
! the legacy external procedures.
module EXCOV_STUB_MOD
  implicit none
  private
  public :: EXCOV, CVINIT_STUB, CVIN_STUB, CVGO_STUB, CVCNOP_STUB, CVBROW_STUB
  public :: CVOUT_STUB, CVKEY_STUB, CVGET_STUB, CVPUT_STUB, CVACTV

contains

  subroutine EXCOV
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !  EXTRA EXTERNAL REFERENCES FOR CVCNOP AND CVBROW CALLS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: ARRAY(12)
    real    :: XDUM(MAXTRE)
    integer :: KEY,I,J,JJ,II
    logical :: LTHIN,LACTV,LNOTBK(12),LKECHO
    character(len=8) :: KEYWRD
    character(len=8) :: NOCOV
    real    :: RDANUW
    integer :: IDANUW
    character(len=8) :: CDANUW
    logical :: LDANUW

    data NOCOV/'*NO COVR'/

    !  ENTRY CVINIT

    entry CVINIT_STUB
    return

    !  ENTRY CVIN

    entry CVIN_STUB (KEYWRD,ARRAY,LNOTBK,LKECHO)
    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    CDANUW = KEYWRD
    RDANUW = ARRAY(1)
    LDANUW = LNOTBK(1)
    LDANUW = LKECHO
    return

    !  ENTRY CVGO

    entry CVGO_STUB (LACTV)
    LACTV = .false.
    return

    !  ENTRY CVCNOP

    entry CVCNOP_STUB(LTHIN)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = LTHIN
    return

    !  ENTRY CVBROW

    entry CVBROW_STUB(LTHIN)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = LTHIN
    return

    !  ENTRY CVOUT

    entry CVOUT_STUB
    return

    !  ENTRY CVKEY

    entry CVKEY_STUB(KEY,KEYWRD)
    KEYWRD = NOCOV

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = KEY
    return

    !     REFERENCES FOR THE PARALLEL PROCESSING SYSTEM.

    !  ENTRY CVGET

    entry CVGET_STUB (XDUM, I, J)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = XDUM(1)
    IDANUW = I
    IDANUW = J
    return

    !  ENTRY CVPUT

    entry CVPUT_STUB (XDUM, I, J, II, JJ)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = XDUM(1)
    IDANUW = I
    IDANUW = J
    IDANUW = II
    IDANUW = JJ
    return

    !  ENTRY CVACTV

    entry CVACTV (LACTV)
    LACTV = .false.
    return

  end subroutine EXCOV

end module EXCOV_STUB_MOD
