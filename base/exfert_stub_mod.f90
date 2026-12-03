!========================================!
!   Provide fertilizer extension stubs   !
!========================================!
! BASE $Id$
! Stubs of the fertilization extension for BC and ON, which do not link it
! (SP08 + MOD14). EXFERT's ENTRY points FFIN and FFERT are renamed FFIN_STUB
! and FFERT_STUB. Each of these variants' BINDIMPL routine binds them to the
! dispatcher in dispatch/exfert_mod.f90 when the program is loaded; callers use
! the dispatcher. The stub bodies are unchanged, except that FFIN takes the
! real routine's ten arguments (IPRMPT, ICYC and IREAD were missing), which
! INITRE passes. The stub still ignores them. EXFERT keeps its name:
! base/exfert.f90 keeps the legacy external procedure.
module EXFERT_STUB_MOD
  implicit none
  private
  public :: EXFERT, FFIN_STUB, FFERT_STUB

contains

  subroutine EXFERT
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTRA EXTERNAL REFERENCES FOR FERTILIZER CALLS

    ! Variables
    logical :: LNOTBK(12),LKECHO
    real    :: ARRAY(12)
    integer :: IRECNT,JOSTND,IPRMPT,ICYC,IREAD
    character(len=8) :: KEYWRD
    character(len=10) :: KARD(12)
    real    :: RDANUW
    integer :: IDANUW
    character(len=1) :: CDANUW
    logical :: LDANUW

    ! ENTRY FFIN

    entry FFIN_STUB (JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)
    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = JOSTND
    IDANUW = IRECNT
    CDANUW = KEYWRD(1:1)
    RDANUW = ARRAY(1)
    LDANUW = LNOTBK(1)
    CDANUW = KARD(1)(1:1)
    IDANUW = IPRMPT
    IDANUW = ICYC
    IDANUW = IREAD
    LDANUW = LKECHO
    return

    ! ENTRY FFIN

    entry FFERT_STUB
    return

  end subroutine EXFERT

end module EXFERT_STUB_MOD
