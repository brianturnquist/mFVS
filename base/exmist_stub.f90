!=======================================!
!   Provide mistletoe extension stubs   !
!=======================================!
! BASE $Id$
! Stubs of the mistletoe extension for CS, LS, NE, ON and SN, which do not link
! it (SP08 + MOD14). EXMIST's ENTRY points MISCNT, MISCPF, MISDAM, MISGET,
! MISIN, MISINF, MISIN0, MISINT, MISKEY, MISMRT, MISPRT, MISPUT, MISPUTZ,
! MISRAN, MISTOE, MSPPPT, MSCHPUT, MSPPGT, MSCHGET, MISACT, MISDGF and MISHGF
! are renamed MISCNT_STUB, MISCPF_STUB, MISDAM_STUB, MISGET_STUB, MISIN_STUB,
! MISINF_STUB, MISIN0_STUB, MISINT_STUB, MISKEY_STUB, MISMRT_STUB, MISPRT_STUB,
! MISPUT_STUB, MISPUTZ_STUB, MISRAN_STUB, MISTOE_STUB, MSPPPT_STUB,
! MSCHPUT_STUB, MSPPGT_STUB, MSCHGET_STUB, MISACT_STUB, MISDGF_STUB and
! MISHGF_STUB. Each of these variants' BINDIMPL routine binds them to the
! dispatcher in dispatch/exmist_mod.f90 when the program is loaded; callers use
! the dispatcher. The stub bodies are unchanged, except that their dummy
! arguments now have the real routines' shapes: PRFCUT is (MAXSP,6), so MISCPF
! zeroes its first column (the same elements as before) as PRFCUT(I,1); MISINF
! takes no argument; and the character buffer of MSCHPUT and MSCHGET is
! CBUFF(LNCBUF), as the real routines declare it (it was a scalar that gfortran
! read as a function, MOD08). EXMIST keeps its name: base/exmist.f90 keeps the
! legacy external procedure.
module EXMIST_STUB_MOD
  private
  public :: EXMIST, MISCNT_STUB, MISCPF_STUB, MISDAM_STUB, MISGET_STUB
  public :: MISIN_STUB, MISINF_STUB, MISIN0_STUB, MISINT_STUB, MISKEY_STUB
  public :: MISMRT_STUB, MISPRT_STUB, MISPUT_STUB, MISPUTZ_STUB, MISRAN_STUB
  public :: MISTOE_STUB, MSPPPT_STUB, MSCHPUT_STUB, MSPPGT_STUB, MSCHGET_STUB
  public :: MISACT_STUB, MISDGF_STUB, MISHGF_STUB

contains

  subroutine EXMIST
    use VARCFG_MOD, only: CFG_MAXSP
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !  Purpose:
    !     Dummy external references for dwarf mistletoe model routines. A
    !  dummy version of function MISDGF is at the end of this file.

    !  Call list definitions (for entry point routines):
    !     ARRAY:  (I)  Array containing keyword entries.
    !     DMFLAG: (IO) Logical flag; TRUE if theres any DM in the stand.
    !     IARRAY: (IO) Array containing random integers between 1 and ISIZE.
    !     ICODE:  (I)  Array of mistletoe damage codes.
    !     IDMR:   (IO) Current tree dwarf mistletoe rating.
    !     IPNT:   (IO) Pointer to current element in print buffer WK3.
    !     ILIMIT: (I)  Size of print buffer WK3.
    !     ISIZE:  (I)  Range of integers in IARRAY.
    !     ITREE:  (I)  Current tree record number.
    !     KEY:    (I)  Keyword number used in MISKEY call list.
    !     KEYWRD: (IO) Character buffer containing keyword name.
    !     LNOTBK: (O)  Logical array depicting blank keyword fields.
    !     MFLAG:  (I)  Logical flag to update WK2 with mistletoe mortality.
    !     MSPCNT: (O)  Array of number of DM infected records by species.
    !     NFLAG:  (O)  Logical flag indicating presence of mistletoe code.
    !     PRFCUT: (O)  Array of mistletoe cutting preferences by species.
    !     WK3:    (IO) Work array used as a print buffer.

    !  Local variable definitions:
    !     NOMIS:  Character buffer used to tell MISKEY this is a no DM run.

    !  Common block variables and parameters:
    !     MAXSP:  From PRGPRM; maximum number species.
    !     MAXTRE: From PRGPRM; maximum number tree records.

    !  PARAMETER INCLUDE FILES.

    ! Common blocks
    include 'PRGPRM.f90'

    !  VARIABLE DECLARATIONS.

    ! Variables
    integer :: I,ITREE,IDMR,KEY,IDMR1,ISIZE,ILIMIT,IPNT,LNCBUF
    logical :: LNOTBK(12),MFLAG,NFLAG,LKECHO
    real    :: ARRAY(12),PRFCUT(MAXSP,6),WK3(MAXTRE)
    integer :: ICODE(6),MSPCNT(MAXSP),IARRAY(MAXTRE)
    character(len=8) :: KEYWRD
    character(len=8) :: NOMIS
    character(len=1) :: CBUFF(LNCBUF)
    real    :: RDANUW
    integer :: IDANUW
    character(len=8) :: CDANUW
    logical :: LDANUW

    ! Data statements
    data NOMIS/'*NO MIST'/

    !  ENTRY MISCNT

    entry MISCNT_STUB(MSPCNT)
    do I = 1,CFG_MAXSP
       MSPCNT(I) = 0
       100 continue
    end do
    return

    !  ENTRY MISCPF

    entry MISCPF_STUB(PRFCUT)
    do I = 1,CFG_MAXSP
       PRFCUT(I,1) = 0.0
       150 continue
    end do
    return

    !  ENTRY MISDAM

    entry MISDAM_STUB(ITREE,ICODE)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITREE
    RDANUW = ICODE(1)
    return

    !  ENTRY MISGET

    entry MISGET_STUB(ITREE,IDMR)
    IDMR = 0

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITREE
    return

    !  ENTRY MISIN

    entry MISIN_STUB(KEYWRD,ARRAY,LNOTBK,LKECHO)
    call ERRGRO(.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    CDANUW = KEYWRD
    RDANUW = ARRAY(1)
    LDANUW = LNOTBK(1)
    LDANUW = LKECHO
    return

    !  ENTRY MISINF

    entry MISINF_STUB
    return

    !  ENTRY MISIN0

    entry MISIN0_STUB
    return

    !  ENTRY MISINT

    entry MISINT_STUB
    return

    !  ENTRY MISKEY (ENTRY POINT IN MISIN)

    entry MISKEY_STUB(KEY,KEYWRD)
    KEYWRD = NOMIS

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = KEY
    return

    !  ENTRY MISMRT

    entry MISMRT_STUB(MFLAG)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    LDANUW = MFLAG
    return

    !  ENTRY MISPRT

    entry MISPRT_STUB
    return

    !  ENTRY MISPUT

    entry MISPUT_STUB(ITREE,IDMR)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITREE
    IDANUW = IDMR
    return

    !  ENTRY MISPUTZ

    entry MISPUTZ_STUB(ITREE,IDMR1)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITREE
    IDANUW = IDMR1
    return

    !  ENTRY MISRAN

    entry MISRAN_STUB(IARRAY,ISIZE)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ISIZE
    IDANUW = IARRAY(1)
    return

    !  ENTRY MISTOE

    entry MISTOE_STUB
    return

    !  ENTRY MSPPPT - PPE -

    entry MSPPPT_STUB (WK3,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = WK3(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

    !  ENTRY MSCHPUT

    entry MSCHPUT_STUB (CBUFF, IPNT, LNCBUF)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    CDANUW(1:1) = CBUFF(1)
    IDANUW = IPNT
    IDANUW = LNCBUF
    return

    !  ENTRY MSPPGT - PPE -

    entry MSPPGT_STUB (WK3,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = WK3(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

    !  ENTRY MSCHGET

    entry MSCHGET_STUB (CBUFF, IPNT, LNCBUF)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    CDANUW(1:1) = CBUFF(1)
    IDANUW = IPNT
    IDANUW = LNCBUF
    return

    !  ENTRY MISACT

    entry MISACT_STUB (NFLAG)
    NFLAG = .false.
    return

  end subroutine EXMIST

    ! Variables
  real function MISDGF_STUB(ITREE,ISPC) result(MISDGF)

    !  **MISDGF--MS  Date of last revision:  04/09/91

    !  Purpose:
    !     This is a dummy version of the mistletoe infection diameter
    !  growth function. It returns MISDGF as 1.0 always (i.e. 100 percent
    !  potential diameter growth).

    !  Call list definitions:
    !     ISPC:   (I) Current tree species.
    !     ITREE:  (I) Current tree record number.
    !     MISDGF: (O) Returns the 10 year proportion of potential diameter
    !                growth due to mistletoe infection.

    MISDGF = 1.0

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITREE
    IDANUW = ISPC
    return

  end function MISDGF_STUB

    ! Variables
  real function MISHGF_STUB(ITREE,ISPC) result(MISHGF)

    !  **MISHGF--MS  Date of last revision:  04/01/11

    !  Purpose:
    !     This is a dummy version of the mistletoe infection height
    !  growth function. It returns MISHGF as 1.0 always (i.e. 100 percent
    !  potential height growth).

    !  Call list definitions:
    !     ISPC:   (I) Current tree species.
    !     ITREE:  (I) Current tree record number.
    !     MISHGF: (O) Returns the 10 year proportion of potential height
    !                growth due to mistletoe infection.

    MISHGF = 1.0

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = ITREE
    IDANUW = ISPC
    return

  end function MISHGF_STUB

end module EXMIST_STUB_MOD
