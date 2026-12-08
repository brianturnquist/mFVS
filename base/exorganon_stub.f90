!=====================================!
!   Provide Organon extension stubs   !
!=====================================!
! BASE $Id$
! Stubs of the ORGANON extension for AK, BC, BM, CA, CI, CR, CS, EC, EM, IE,
! KT, LS, NC, NE, ON, PN, SN, SO, TT, UT, WC and WS, which do not link it (SP08
! + MOD14). EXORGANON's ENTRY points ORIN, ORGTRIP, ORGTAB and GETORGV are
! renamed ORIN_STUB, ORGTRIP_STUB, ORGTAB_STUB and GETORGV_STUB. Each of these
! variants' BINDIMPL routine binds them to the dispatcher in
! dispatch/exorganon_mod.f90 when the program is loaded; callers use the
! dispatcher. The stub bodies are unchanged, except that ORIN takes the real
! routine's three arguments (LNOTRE was missing) and ORGTAB none (it declared
! two); their callers pass the real lists. The stubs still ignore their
! arguments. EXORGANON keeps its name: base/exorganon.f90 keeps the legacy
! external procedure.
module EXORGANON_STUB_MOD
  implicit none
  private
  public :: EXORGANON, ORIN_STUB, ORGTRIP_STUB, ORGTAB_STUB, GETORGV_STUB

contains

  subroutine EXORGANON
    implicit none

    !  SATISFY EXTERNAL REFRENCES FOR THE ORGANON EXTENSION

    ! Variables
    logical :: DEBUG,LKECHO,LNOTRE
    integer :: I,ITFN
    real    :: VAL
    integer :: IDANUW
    logical :: LDANUW

    !  ENTRY ORIN   CALLED FROM INITRE

    entry ORIN_STUB(DEBUG,LKECHO,LNOTRE)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = DEBUG
    LDANUW = LKECHO
    LDANUW = LNOTRE
    return

    !  ENTRY ORGTRIP   CALLED FROM TRIPLE

    entry ORGTRIP_STUB(I,ITFN)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I
    IDANUW = ITFN
    return

    !  ENTRY ORGTAB   CALLED FROM INITRE

    entry ORGTAB_STUB
    return

    !  ENTRY GETORGV   CALLED FROM EVTSTV

    entry GETORGV_STUB(I,VAL)
    VAL = 0.

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I
    return

  end subroutine EXORGANON

end module EXORGANON_STUB_MOD
