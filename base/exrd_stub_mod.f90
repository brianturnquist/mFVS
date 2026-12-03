!==========================================!
!   Provide root disease extension stubs   !
!==========================================!
! BASE $Id$
! Stubs of the root disease extension for AK, CA, CS, LS, NE, OC, ON, OP and
! SN, which do not link it (SP08 + MOD14). EXRD's ENTRY points RDIN, RDATV,
! RDTRES, RDINIT, RDDAM, RDTRP, RDPRIN, RDESIN, RDTREG, RDCMPR, RDSTR, RDESCP,
! RDESTB, RDMN1, RDMN2, RDPR, RDTRIP, RDTDEL, RDKEY, RDPPPT and RDPPGT are
! renamed RDIN_STUB, RDATV_STUB, RDTRES_STUB, RDINIT_STUB, RDDAM_STUB,
! RDTRP_STUB, RDPRIN_STUB, RDESIN_STUB, RDTREG_STUB, RDCMPR_STUB, RDSTR_STUB,
! RDESCP_STUB, RDESTB_STUB, RDMN1_STUB, RDMN2_STUB, RDPR_STUB, RDTRIP_STUB,
! RDTDEL_STUB, RDKEY_STUB, RDPPPT_STUB and RDPPGT_STUB. Each of these variants'
! BINDIMPL routine binds them to the dispatcher in dispatch/exrd_mod.f90 when
! the program is loaded; callers use the dispatcher. The stub bodies are
! unchanged, except that RDCMPR's arrays are declared (MAXTRE), RDESTB's
! probability is the scalar ANS, and the restart buffer WK3 of RDPPPT and
! RDPPGT is an array, as in the real routines. The stubs still ignore their
! arguments. EXRD keeps its name: base/exrd.f90 keeps the legacy external
! procedure.
module EXRD_STUB_MOD
  implicit none
  private
  public :: EXRD, RDIN_STUB, RDATV_STUB, RDTRES_STUB, RDINIT_STUB, RDDAM_STUB
  public :: RDTRP_STUB, RDPRIN_STUB, RDESIN_STUB, RDTREG_STUB, RDCMPR_STUB
  public :: RDSTR_STUB, RDESCP_STUB, RDESTB_STUB, RDMN1_STUB, RDMN2_STUB
  public :: RDPR_STUB, RDTRIP_STUB, RDTDEL_STUB, RDKEY_STUB, RDPPPT_STUB
  public :: RDPPGT_STUB

contains

  subroutine EXRD
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTRA EXTERNAL REFERENCES FOR THE WESTERN ROOT DISEASE MODEL
    !     VERSION 3.0

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ICODES(6),I3(MAXTRE),I2(MAXTRE),ITN1,ITN2,II,I,I1,II1
    integer :: ILIMIT,IPNT,II2,III2,KEY
    real    :: ARRAY(12),R1(MAXTRE),RR2,RR1,OLD,WK3(*),ANS
    logical :: L,LNOTBK(12),LTR,LTEE,LKECHO
    character(len=8) :: KEYWRD
    character(len=8) :: NORR
    real    :: RDANUW
    integer :: IDANUW
    character(len=8) :: CDANUW
    logical :: LDANUW

    data NORR/'*NO RROT'/

    !  ENTRY RDIN CALLED FROM INITRE

    entry RDIN_STUB (KEYWRD,ARRAY,LNOTBK,LKECHO)
    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = ARRAY(1)
    CDANUW(1:8) = KEYWRD(1:8)
    LDANUW = LNOTBK(1)
    LDANUW = LKECHO
    return

    !  ENTRY RDATV CALLED FROM INTREE

    entry RDATV_STUB(L,LTEE)
    L = .false.
    LTEE = .false.
    return

    !  ENTRY RDTRES CALLED FROM INTREE

    entry RDTRES_STUB (ITN1,ITN2)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITN1
    IDANUW = ITN2
    return

    !  ENTRY RDINIT CALLED FROM INITRE

    entry RDINIT_STUB
    return

    !  ENTRY RDDAM CALLED FROM DAMCDS

    entry RDDAM_STUB  (II,ICODES)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = II
    IDANUW = ICODES(1)
    return

    !  ENTRY RDTRP CALLED FROM MAIN, GRINCR

    entry RDTRP_STUB(LTR)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = LTR
    return

    !  ENTRY RDPRIN CALLED FROM NOTRE

    entry RDPRIN_STUB (I)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I
    return

    !  ENTRY RDESIN CALLED FROM INITRE

    entry RDESIN_STUB
    return

    ! RDTREG CALLED FROM GRADD

    entry RDTREG_STUB
    return

    !  ENTRY RDCMPR CALLED FROM COMPRS

    entry RDCMPR_STUB (I1,R1,I2,I3)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1
    IDANUW = I2(1)
    IDANUW = I3(1)
    RDANUW = R1(1)
    return

    !  ENTRY RDSTR CALLED FROM CUTS

    entry RDSTR_STUB (II1,RR1,RR2)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = II1
    RDANUW = RR1
    RDANUW = RR2
    return

    !  ENTRY RDESCP CALLED FROM ESTAB, ESUCKR

    entry RDESCP_STUB (II1,II2)
    II2 = II1
    return

    !  ENTRY RDESTB CALLED FROM ESTAB

    entry RDESTB_STUB (I1,ANS)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1
    RDANUW = ANS
    return

    !  ENTRY RDMN1 CALLED FROM MAIN

    entry RDMN1_STUB (II)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = II
    return

    !  ENTRY RDMN2 CALLED FROM GRINCR

    entry RDMN2_STUB (OLD)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = OLD
    return

    !  ENTRY RDPR CALLED FROM MAIN

    entry RDPR_STUB
    return

    !  ENTRY RDTRIP CALLED FROM TRIPLE

    entry RDTRIP_STUB (II1,III2,RR1)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = II1
    IDANUW = III2
    RDANUW = RR1
    return

    !  ENTRY RDTDEL CALLED FROM TREDEL

    entry RDTDEL_STUB (II1,II2)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = II1
    IDANUW = II2
    return

    !  ENTRY RDKEY CALLED FROM OPLIST

    entry RDKEY_STUB (KEY,KEYWRD)
    KEYWRD = NORR

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = KEY
    return

    !  ENTRY RDPPPT - PPE -

    entry RDPPPT_STUB (WK3,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = WK3(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

    !  ENTRY RDPPGT - PPE -

    entry RDPPGT_STUB (WK3,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = WK3(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

  end subroutine EXRD

end module EXRD_STUB_MOD
