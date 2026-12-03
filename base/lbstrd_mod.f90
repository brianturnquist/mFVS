!=====================!
!   Read label sets   !
!=====================!
! BASE $Id$
! Checked home of LBSTRD (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/lbstrd.f90 keeps the legacy
! external procedure.
module LBSTRD_MOD
  implicit none
  private
  public :: LBSTRD

contains

  subroutine LBSTRD (IREAD,LENSET,SET,IRECNT,RECORD,KODE,WRK1,WRK2)
    use ISTLNB_MOD, only: ISTLNB
    use LBGET1_MOD, only: LBGET1
    use LBUNIN_MOD, only: LBUNIN
    implicit none

    !     READ RECORDS FORM IREAD AND FORM A SET IN STRING SET WITH
    !     A TOTAL STRING LENGTH OF LENSET.  (FOR STAND AND ACTIVITY LABELS).

    !     PART OF THE LABEL PROCESSING COMPONENT OF THE PROGNOSIS SYSTEM
    !     N.L. CROOKSTON -- INTERMOUNTAIN RESEARCH STATION -- JAN 1987

    !     IREAD = DATA SET REFERENCE NUMBER
    !     LENSET= THE LENGTH OF THE STRING HOLDING THE SET
    !     SET   = THE STRING HOLDING THE SET
    !     IRECNT= NUMBER OF RECORDS READ ON IREAD.
    !     RECROD= INPUT RECORD
    !     KODE  = 0, OK,
    !             1, INFORMATION OVERFILLS STRING HOLDING THE SET,
    !             2, END-OF-DATA ON IREAD.

    !     THE FOLLOWING RULES ARE FOLLOWED:

    !     1.  LEADING BLANKS ARE DELETED, STRINGS OF OVER 1 BLANK ARE
    !         CONVERTED TO ONE BLANK, BLANKS FOUND BETWEEN A NON-BLANK
    !         CHAR. AND A COMMA ARE DELETED.
    !     2.  ONE BLANK IS ADDED, IF NEEDED, FOLLOWING A COMMA.
    !     3.  THE LAST MEMBER OF THE SET IS NOT FOLLOWED BY A COMMA.
    !     4.  NULL-STRING AND ONE-BLANK SET MEMBERS ARE DELETED
    !     5.  DUPLICATE SET MEMBERS ARE DELETED (A SINGLE MEMBER CAN
    !         NOT OCCUR TWICE).
    !     6.  PERIODS ARE DELETED.
    !     7.  CONTINUATION RECORDS FOLLOW RECORDS ENDING WITH AN '&'.

    ! Variables
    character(len=250) :: SET
    character(len=250) :: WRK1
    character(len=250) :: WRK2
    character(len=*) :: RECORD
    integer :: KODE,IRECNT,LENSET,IREAD,IRPS,KGET,LNWRK1,LNWRK2,KINT
    integer :: I

    !     INITIALIZE RETURN CODE, LENSET, AND SET.

    KODE = 0
    LENSET = 0
    SET = ' '
    IRPS = 0

    !     LOOP OVER ALL INPUT MEMBERS.

    10 continue

    !     GET ONE MEMBER FROM THE INPUT FILE.

    call LBGET1 (IREAD,IRECNT,RECORD,IRPS,LNWRK2,WRK2,0,KGET)
    KODE = KGET
    if (KODE.gt.0) goto 100

    !     IF THE LENGTH OF THE MEMBER IS ZERO, THEN NO MEMBER WAS FOUND.

    if (LNWRK2.eq.0) goto 100

    !     FIND THE UNION OF THE MEMBER WITH THE CURRENT SET.

    LNWRK1 = LENSET
    WRK1 = SET
    call LBUNIN (LNWRK1,WRK1,LNWRK2,WRK2,LENSET,SET,KINT)
    if (KINT.gt.0) then

       !        IF THE LABEL SET IS FULL, DROP RECORDS AS NECESSARY
       !        TO PASS BY THE END OF THE LABEL SET DEFINITION.

       20 continue
       I = ISTLNB(RECORD)
       if (I.gt.0) then
          if (RECORD(I:I).eq.'&') then
             read (IREAD,'(A)',end = 200) RECORD
             IRECNT = IRECNT+1
             goto 20
          end if
       end if
    end if
    KODE = KINT
    if (KODE.gt.0) goto 100

    !     LOOP TO GET ANOTHER MEMBER, UNLESS SIGNALED THAT NO MORE EXIST.

    goto 10

    100 continue
    return
    200 continue
    KODE = 2
    return
  end subroutine LBSTRD

end module LBSTRD_MOD
