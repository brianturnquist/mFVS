!==========================!
!   Intersect label sets   !
!==========================!
! BASE $Id$
! Checked home of LBINTR (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/lbintr.f90 keeps the legacy
! external procedure.
module LBINTR_MOD
  implicit none
  private
  public :: LBINTR

contains

  subroutine LBINTR (LEN1,SET1,LEN2,SET2,LNINTR,INTRST,KODE)
    use LB1MEM_MOD, only: LB1MEM
    use LBMEMR_MOD, only: LBMEMR
    implicit none

    !     SET INTERSECTION OPERATION

    !     PART OF THE LABEL PROCESSING COMPONENT OF THE PROGNOSIS SYSTEM
    !     N.L. CROOKSTON -- INTERMOUNTAIN RESEARCH STATION -- JAN 1987

    !     LEN1  = LENGTH OF THE DEFINED PART OF THE STRING SET1
    !     SET1  = C*250 STRING CONTAINING THE FIRST SET
    !     LEN2  = LENGTH OF SECOND STRING
    !     SET2  = C*250 STRING CONTAINING THE SECOND SET
    !     LNINTR= THE LENGTH OF THE INTRST SET STRING
    !     INTRST= C*250 SET CONTAINING THE INTERSECTION
    !     KODE  = RETURN CODES: 0= OK, 1=INTRST IS OVER 250 CHARS
    !             (THE ROUTINE CREATES AS MUCH OF AN INTERSECTION AS
    !             POSSIBLE WITHOUT CREATING A PARTIAL LABEL)

    ! Variables
    character(len=250) :: SET1
    character(len=250) :: SET2
    character(len=250) :: INTRST
    character(len=250) :: WRKS1
    character(len=250) :: WRKS2
    integer :: KODE,LNINTR,LEN1,LEN2,IP,LENWRK

    !     INITIALIZE THE RETURN CODE TO ZERO AND THE INTRST TO ZERO LENGTH.

    KODE = 0
    LNINTR = 0
    INTRST = ' '

    !     IF EITHER OF THE SETS HAVE ZERO LENGTH OR IF EATHER SET IS
    !     UNDEFINED, THE INTERSECTION IS AN EMPTY SET.

    if (LEN1.le.0 .or. LEN2.le.0) then
       LNINTR = 0
       goto 20
    end if

    !     BOTH SETS HAVE GREATER THAN ZERO LENGTH...PROCEED WITH THE
    !     INTERSECTION.

    !     LOOP THRU ALL OF THE MEMBERS OF THE FIRST SET.

    IP = 1
    10 continue

    !     IF IP IS EQUAL TO THE LENGTH OF THE FIRST SET, END THE LOOP.

    if (IP.gt.LEN1) goto 20

    !     LET WRKS1 BE THE FIRST MEMBER OF SET1 BETWEEN LOCATION IP
    !     AND THE END OF THE STRING HOLDING SET1.

    call LB1MEM (IP,LEN1,SET1,LENWRK,WRKS1)

    !     FIND OUT IF WRKS1 IS IN SET2.  IF IT IS, THEN ADD IT
    !     ONTO THE END OF THE INTERSECTION SET (IF THERE IS ROOM).

    if (LBMEMR(LENWRK,WRKS1,LEN2,SET2)) then
       if (LNINTR.eq.0) then
          INTRST = WRKS1
          LNINTR = LENWRK
       else
          if (LNINTR+LENWRK+2.le.250) then
             WRKS2 = INTRST(1:LNINTR) // ', ' // WRKS1(1:LENWRK)
             LNINTR = LNINTR+LENWRK+2
             INTRST = WRKS2
          else
             KODE = 1
          end if
       end if
    end if

    !     SET THE IP TO THE LAST CHARACTER OF THE CURRENT MEMBER PLUS 2
    !     (ONE FOR THE COMMA AND ANOTHER FOR THE BLANK THAT PRECEDES EACH
    !     OF THE MEMBERS PAST THE FIRST ONE).

    IP = IP+LENWRK+2

    !     BRANCH BACK TO PROCESS THE NEXT LABEL.

    goto 10
    20 continue
    return
  end subroutine LBINTR

end module LBINTR_MOD
