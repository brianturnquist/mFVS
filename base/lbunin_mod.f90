!==================================!
!   Form the union of label sets   !
!==================================!
! BASE $Id$
! Checked home of LBUNIN (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/lbunin.f90 keeps the legacy
! external procedure.
module LBUNIN_MOD
  implicit none
  private
  public :: LBUNIN

contains

  subroutine LBUNIN (LEN1,SET1,LEN2,SET2,LNUNIN,UNION,KODE)
    use LB1MEM_MOD, only: LB1MEM
    use LBMEMR_MOD, only: LBMEMR
    implicit none

    !     SET UNION OPERATION

    !     PART OF THE LABEL PROCESSING COMPONENT OF THE PROGNOSIS SYSTEM
    !     N.L. CROOKSTON -- INTERMOUNTAIN RESEARCH STATION -- JAN 1987

    !     LEN1  = LENGTH OF THE DEFINED PART OF THE STRING SET1 IS IN
    !     SET1  = C*250 STRING CONTAINING THE FIRST SET
    !     LEN2  = LENGTH OF SECOND STRING
    !     SET2  = C*250 STRING CONTAINING THE SECOND SET
    !     LNUNIN= THE LENGTH OF THE UNION SET STRING
    !     UNION = C*250 SET CONTAINING THE UNION
    !     KODE  = RETURN CODES: 0= OK, 1=UNION IS OVER 250 CHARS
    !             (THE ROUTINE CREATES AS MUCH OF A UNION IS POSSIBLE
    !             WITHOUT CREATING A PARTIAL LABEL).

    ! Variables
    character(len=250) :: SET1
    character(len=250) :: SET2
    character(len=250) :: UNION
    character(len=250) :: WRKS1
    character(len=250) :: WRKS2
    integer :: KODE,LNUNIN,LEN1,LEN2,IP,LENWRK

    !     INITIALIZE THE RETURN CODE TO ZERO AND THE UNION TO ZERO LENGTH.

    KODE = 0
    LNUNIN = 0
    UNION = ' '

    !     IF EITHER OF THE SETS HAVE ZERO LENGTH OR IF THEY ARE UNDEFINED,
    !     THE UNION IS THE OTHER SET (UNLESS IT, TOO, IS UNDEFINED OR HAS
    !     ZERO LENGTH).

    if (LEN1.le.0) then
       if (LEN2.gt.0) then
          LNUNIN = LEN2
          UNION = SET2
       end if
       goto 20
    end if
    if (LEN2.le.0) then
       if (LEN1.gt.0) then
          LNUNIN = LEN1
          UNION = SET1
       end if
       goto 20
    end if

    !     BOTH SETS HAVE GREATER THAN ZERO LENGTH...PROCEED WITH THE
    !     UNION.  START WITH THE FIRST SET AS THE UNION.

    UNION = SET1
    LNUNIN = LEN1

    !     CONCATINATE MEMBERS OF THE SECOND SET THAT ARE NOT ALREADY
    !     MEMBERS OF THE UNION.

    !     LOOP THRU ALL OF THE MEMBERS OF THE SECOND SET.

    IP = 1
    10 continue

    !     IF IP IS EQUAL TO THE LENGTH OF THE SECOND SET, END THE LOOP.

    if (IP.gt.LEN2) goto 20

    !     LET WRKS1 BE THE FIRST MEMBER OF SET2 BETWEEN LOCATION IP
    !     AND THE END OF THE STRING HOLDING SET2.

    call LB1MEM (IP,LEN2,SET2,LENWRK,WRKS1)

    !     FIND OUT IF WRKS1 IS IN THE UNION.  IF IT IS NOT, THEN ADD IT
    !     ONTO THE END (IF THERE IS ROOM).

    if (.not.LBMEMR(LENWRK,WRKS1,LNUNIN,UNION)) then
       if (LNUNIN+LENWRK+2.le.250) then
          WRKS2 = UNION(1:LNUNIN) // ', ' // WRKS1(1:LENWRK)
          LNUNIN = LNUNIN+LENWRK+2
          UNION = WRKS2
       else
          KODE = 1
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
  end subroutine LBUNIN

end module LBUNIN_MOD
