!======================================!
!   Provide economic extension stubs   !
!======================================!
! BASE $Id$
! Stubs of the economics extension for BC and ON, which do not link it (SP08 +
! MOD14). EXECON's ENTRY points ECSETP, ECSTATUS, ECHARV, ECCALC,
! GETISPRETENDACTIVE, ECIN, ECKEY, ECINIT, ECVOL, ECNGET and ECNPUT are renamed
! ECSETP_STUB, ECSTATUS_STUB, ECHARV_STUB, ECCALC_STUB,
! GETISPRETENDACTIVE_STUB, ECIN_STUB, ECKEY_STUB, ECINIT_STUB, ECVOL_STUB,
! ECNGET_STUB and ECNPUT_STUB. Each of these variants' BINDIMPL routine binds
! them to the dispatcher in dispatch/execon_mod.f90 when the program is loaded;
! callers use the dispatcher. The stub bodies are unchanged, except that each
! ENTRY now declares its dummy arguments as the real routine does (type, shape
! and intent); ECVOL takes the real routine's four arguments, not the five of
! an older ECVOL, and dummies that two entries declare differently are renamed
! in the later entry. The stubs still ignore their arguments. EXECON keeps its
! name: base/execon.f90 keeps the legacy external procedure.
module EXECON_STUB_MOD
  implicit none
  private
  public :: EXECON, ECSETP_STUB, ECSTATUS_STUB, ECHARV_STUB, ECCALC_STUB
  public :: GETISPRETENDACTIVE_STUB, ECIN_STUB, ECKEY_STUB, ECINIT_STUB
  public :: ECVOL_STUB, ECNGET_STUB, ECNPUT_STUB

contains

  subroutine EXECON
    use ERRGRO_MOD, only: ERRGRO
    use ECNCOM_MOD, only: MAX_LOGS, ISECONTOBE
    implicit none

    !     EXTRA EXTERNAL REFERENCES FOR THE ECON EXTENSION.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    !  SP08 + MOD14: EACH ENTRY DECLARES ITS DUMMY ARGUMENTS AS THE REAL ECON
    !  ROUTINE DOES (TYPE, SHAPE AND INTENT), SO THAT IT CAN BE BOUND TO THE
    !  DISPATCHER IN DISPATCH/EXECON_MOD.F90. WHERE TWO ENTRIES NEED DIFFERENT
    !  DECLARATIONS FOR ONE NAME, THE LATER ENTRY'S DUMMY IS RENAMED. THE STUBS
    !  STILL IGNORE THEM.
    integer, intent(in) :: IY(*)
    integer, intent(in) :: I1,I2,I3,IARRAY(I2)
    real,    intent(in) :: BFPERTREE,D,ARRAY22,GROSPC
    real    :: PREM2
    integer, intent(in) :: IS,IT,ICYC,IY_ECHARV(MAXCY1)
    integer, intent(in) :: IY_ECCALC(MAXCY1),II
    character(len=4),  intent(in) :: CARRAY(MAXSP),CH1_4
    character(len=26), intent(in) :: NPLT
    character(len=72), intent(in) :: ITITLE
    logical, intent(out) :: LPRTND
    integer, intent(inout) :: IRECNT,IREAD,JOSTND,ICYC_ECIN
    character(len=4), intent(in) :: CARRAY2(MAXSP,3)
    logical :: LKECHO
    integer, intent(in) :: ISPGRP(10,52)
    integer :: KEY
    character(len=8) :: KEYWRD
    integer, intent(in) :: TREEID
    real,    intent(in) :: LOGDIA(MAX_LOGS+1,3),LOGVOL(7,MAX_LOGS)
    logical :: LTMP
    real    :: ARRAY(MAXTRE)
    integer :: IPNT,ILIMIT
    real    :: RDANUW
    integer :: IDANUW
    character(len=1) :: CDANUW
    logical :: LDANUW

    ! ENTRY ECSETP CALLED FROM CUTS

    entry ECSETP_STUB(IY)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = IY(1)
    return

    ! ENTRY ECSETP CALLED FROM GRINCR

    entry ECSTATUS_STUB(I3, I2, IARRAY, I1)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I3
    IDANUW = I2
    IDANUW = IARRAY(1)
    IDANUW = I1
    return

    ! ENTRY ECHARV CALLED FROM CUTS

    entry ECHARV_STUB (BFPERTREE,D,ARRAY22,GROSPC,PREM2,IS, &
         & IT,ICYC,IY_ECHARV)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = BFPERTREE
    RDANUW = D
    RDANUW = ARRAY22
    RDANUW = GROSPC
    RDANUW = PREM2
    IDANUW = IS
    IDANUW = IT
    IDANUW = ICYC
    IDANUW = IY_ECHARV(1)
    return

    ! ENTRY ECCALC CALLED FROM GRADD

    entry ECCALC_STUB(IY_ECCALC,II,CARRAY, CH1_4, NPLT, ITITLE)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = IY_ECCALC(1)
    IDANUW = II
    CDANUW = CARRAY(1)(1:1)
    CDANUW = CH1_4(1:1)
    CDANUW = NPLT(1:1)
    CDANUW = ITITLE(1:1)
    return

    ! ENTRY ECLOAD CALLED FROM CUTS

    entry GETISPRETENDACTIVE_STUB(LPRTND)
    LPRTND = .false.
    return

    ! ENTRY ECIN CALLED FROM INITRE

    entry ECIN_STUB(IRECNT,IREAD,JOSTND,CARRAY2,ICYC_ECIN,LKECHO,ISPGRP)
    call ERRGRO (.true.,11)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = IRECNT
    IDANUW = IREAD
    IDANUW = JOSTND
    CDANUW = CARRAY2(1,1)(1:1)
    IDANUW = ICYC_ECIN
    LDANUW = LKECHO
    IDANUW = ISPGRP(1,1)
    return

    ! ENTRY ECKEY CALLED FROM OPLIST

    entry ECKEY_STUB (KEY,KEYWRD)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    CDANUW = KEYWRD(1:1)
    IDANUW = KEY
    return

    ! ENTRY ECINIT CALLED FROM INITRE

    entry ECINIT_STUB
    isEconToBe = .false.
    return

    ! ENTRY ECVOL CALLED FROM VOLS

    entry ECVOL_STUB (TREEID,LOGDIA,LOGVOL,LTMP)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = TREEID
    RDANUW = LOGDIA(1,1)
    RDANUW = LOGVOL(1,1)
    LDANUW = LTMP
    return

    ! ENTRY ECNGET CALLED FROM GETSTD

    entry ECNGET_STUB (ARRAY,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = ARRAY(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

    ! ENTRY ECNPUT CALLED FROM PUTSTD

    entry ECNPUT_STUB (ARRAY,IPNT,ILIMIT)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    RDANUW = ARRAY(1)
    IDANUW = IPNT
    IDANUW = ILIMIT
    return

  end subroutine EXECON

end module EXECON_STUB_MOD
