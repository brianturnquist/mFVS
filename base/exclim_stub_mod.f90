!=====================================!
!   Provide climate extension stubs   !
!=====================================!
! BASE $Id$
! Stubs of the climate extension for AK, CS, LS, NE, ON and SN, which do not
! link it (SP08 + MOD14). EXCLIM's ENTRY points CLINIT, CLACTV, CLSETACTV,
! CLPUT, CLGET, CLIN, CLKEY, CLGMULT, CLMORTS, CLMAXDEN, CLAUESTB and CLSPVIAB
! are renamed CLINIT_STUB, CLACTV_STUB, CLSETACTV_STUB, CLPUT_STUB, CLGET_STUB,
! CLIN_STUB, CLKEY_STUB, CLGMULT_STUB, CLMORTS_STUB, CLMAXDEN_STUB,
! CLAUESTB_STUB and CLSPVIAB_STUB. Each of these variants' BINDIMPL routine
! binds them to the dispatcher in dispatch/exclim_mod.f90 when the program is
! loaded; callers use the dispatcher. The stub bodies are unchanged, except
! that WK3 is assumed-size, as in the real CLPUT and CLGET. EXCLIM keeps its
! name: base/exclim.f90 keeps the legacy external procedure.
module EXCLIM_STUB_MOD
  implicit none
  private
  public :: EXCLIM, CLINIT_STUB, CLACTV_STUB, CLSETACTV_STUB, CLPUT_STUB
  public :: CLGET_STUB, CLIN_STUB, CLKEY_STUB, CLGMULT_STUB, CLMORTS_STUB
  public :: CLMAXDEN_STUB, CLAUESTB_STUB, CLSPVIAB_STUB

contains

  subroutine EXCLIM
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTRA EXTERNAL REFERENCES FOR CLIMATE EXTENSION CALLS

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG,LKECHO,L
    integer :: KEY,IPNT,ILIMIT,ISP,IRC
    character(len=8) :: KEYWRD
    character(len=8) :: NOCLIM
    real    :: SDIDEF(MAXSP),XMAX,TREEMULT(MAXTRE),WK3(*),VIA
    real    :: RDANUW
    integer :: IDANUW
    logical :: LDANUW

    data NOCLIM/'*NO CLIM'/

    !  ENTRY CLINIT

    entry CLINIT_STUB
    return

    !  ENTRY CLACTV

    entry CLACTV_STUB (L)
    L = .false.
    return

    !  ENTRY CLSETACTV

    entry CLSETACTV_STUB (L)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = L
    return

    !  ENTRY CLPUT

    entry CLPUT_STUB (WK3,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = WK3(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

    !  ENTRY CLGET

    entry CLGET_STUB (WK3,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = WK3(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

    !  ENTRY CLIN

    entry CLIN_STUB  (DEBUG,LKECHO)
    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = DEBUG
    LDANUW = LKECHO
    return

    !  ENTRY CLKEY

    entry CLKEY_STUB(KEY,KEYWRD)
    KEYWRD = NOCLIM

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = KEY
    return

    !  ENTRY CLGMULT

    entry CLGMULT_STUB(TREEMULT)
    TREEMULT = 1.
    return

    !  ENTRY CLMORTS

    entry CLMORTS_STUB
    return

    !  ENTRY CLMAXDEN

    entry CLMAXDEN_STUB (SDIDEF,XMAX)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = SDIDEF(1)
    RDANUW = XMAX
    return

    !  ENTRY CLAUESTB

    entry CLAUESTB_STUB
    return

    !  ENTRY CLSPVIAB

    entry CLSPVIAB_STUB (ISP,VIA,IRC)
    IRC = 1

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = VIA
    IDANUW = ISP
    return

  end subroutine EXCLIM

end module EXCLIM_STUB_MOD
