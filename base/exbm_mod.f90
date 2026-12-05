!=========================================!
!   Provide pine beetle extension stubs   !
!=========================================!
! BASE $Id$
! Checked pine beetle stubs. Each diagnostic receives its own output unit
! and keyword record number (bug 13).
module EXBM_MOD
  implicit none
  private
  public :: BMIN, BMPPIN, BMSLSH, BMTRIP, BMKEY, BMDAM, BMLNKD

contains

  subroutine EXBM
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     EXTERNAL REFERENCES FOR THE Westwide Pine Beetle model

    ! Variables
    integer :: I3(6),JOPPRT,IRECNT,IREAD,I2,I1,KEY

    character(len=8) :: NOBM
    character(len=8) :: KEYWRD
    logical :: LACTV,LKECHO
    real    :: XBM1,XBM2
    real    :: RDANUW
    integer :: IDANUW

    data NOBM/'**NO BM '/

    ! The primary EXBM call remains a no-op after removing its first ENTRY.
    return

    ! BMPPIN CALLED FROM PPIN

    entry BMPPIN(IREAD,IRECNT,JOPPRT)
    write(JOPPRT,10) NOBM,IRECNT
    call ERRGRO (.true.,11)
    10 format (/1X,A8,'RECORD: ', I6)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = IREAD
    return

    ! BMSLSH CALLED FROM CUTS

    entry BMSLSH (I1,XBM1,XBM2,I2)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1
    IDANUW = I2
    RDANUW = XBM1
    RDANUW = XBM2
    return

    ! BMTRIP CALLED FROM TRIPLE

    entry BMTRIP (I1,I2,XBM1)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1
    IDANUW = I2
    RDANUW = XBM1
    return

    ! BMKEY CALLED FROM OPLIST

    entry BMKEY (KEY,KEYWRD)
    KEYWRD = NOBM

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = KEY
    return

    ! BMDAM  CALLED FROM DAMCDS

    entry BMDAM (I1,I3)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    if (.true.)return
    IDANUW = I1
    IDANUW = I3(1)
    return

    ! BMIN  CALLED FROM INITRE

    entry BMIN(LKECHO,JOPPRT,IRECNT)
    if (LKECHO)write(JOPPRT,10) NOBM,IRECNT
    call ERRGRO (.true.,11)
    return

    ! BMLNKD  CALLED FROM DBSIN

    entry BMLNKD(LACTV)
    LACTV = .false.
    return

  end subroutine EXBM

end module EXBM_MOD
