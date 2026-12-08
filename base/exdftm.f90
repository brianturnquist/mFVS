!==========================================!
!   Provide tussock moth extension stubs   !
!==========================================!
! BASE $Id$
! Checked home of EXDFTM, TMINIT, DFTMIN, TMDAM, TMOPS, TMCOUP, DFTMGO, TMBMAS,
! TMOUT, TMKEY (MOD14). Internal callers import them from this module, so the
! compiler checks their arguments; base/exdftm.f90 keeps the legacy external
! procedures.
module EXDFTM_MOD
  implicit none
  private
  public :: EXDFTM, TMINIT, DFTMIN, TMDAM, TMOPS, TMCOUP, DFTMGO, TMBMAS, TMOUT
  public :: TMKEY

contains

  subroutine EXDFTM
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTRA EXTERNAL REFERENCES FOR DFTM CALLS

    ! Variables
    integer :: II,KEY
    integer :: ICODES(6)
    logical :: L,LKECHO
    character(len=8) :: KEYWRD
    character(len=8) :: NODFTM
    integer :: IDANUW
    logical :: LDANUW

    data NODFTM/'*NO DFTM'/

    !  ENTRY TMINIT

    entry TMINIT
    return

    !  ENTRY DFTMIN

    entry DFTMIN(LKECHO)
    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = LKECHO
    return

    !  ENTRY TMDAM

    entry TMDAM (II,ICODES)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = II
    IDANUW = ICODES(1)
    return

    !  ENTRY TMOPS

    entry TMOPS
    return

    !  ENTRY TMCOUP

    entry TMCOUP
    return

    !  ENTRY DFTMGO

    entry DFTMGO (L)
    L = .false.
    return

    !  ENTRY TMBMAS

    entry TMBMAS
    return


    !  ENTRY TMOUT

    entry TMOUT
    return

    !  ENTRY TMKEY

    entry TMKEY(KEY,KEYWRD)
    KEYWRD = NODFTM

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = KEY
    return

  end subroutine EXDFTM

end module EXDFTM_MOD
