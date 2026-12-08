!=====================================!
!   Read the first label set member   !
!=====================================!
! BASE $Id$
! Checked home of LB1MEM (MOD10a). Internal callers import it from this
! module, so the compiler checks their arguments; base/lb1mem.f90 keeps the
! legacy external procedure.
module LB1MEM_MOD
  implicit none
  private
  public :: LB1MEM

contains

  subroutine LB1MEM (IP1,IP2,SETIN,LENONE,ONEMEM)
    implicit none

    !     GET THE FIRST MEMBER OF SETIN FOUND BETWEEN LOCATION IP1
    !     AND IP2 AND RETURN IT AS STRING ONEMEM WITH LENGTH LENONE.

    !     PART OF THE LABEL PROCESSING COMPONENT OF THE PROGNOSIS SYSTEM
    !     N.L. CROOKSTON -- INTERMOUNTAIN RESEARCH STATION -- JAN 1987

    !     IP1   = THE STARTING POSITION FOR THE SET MEMBER
    !     IP2   = THE LAST POSITION THAT WILL BE CHECKED FOR SET MEMBERSHIP
    !     SETIN = THE STRING HOLDING THE FIRST SET
    !     LENONE= THE LENGTH OF THE MEMBER, ZERO IF NO MEMBER EXISTS.
    !     ONEMEM= THE STRING HOLDING THE FIRST MEMBER

    ! Variables
    integer :: LENONE,IP1,IP2,LCOMMA,IEND
    character(len=250) :: SETIN
    character(len=250) :: ONEMEM

    !     INITIALIZE THE LENGTH OF THE MEMBER TO ZERO.

    LENONE = 0

    !     IF THE NUMBER OF CHARACTERS BETWEEN IP1 AND IP2 IS LESS THAN
    !     OR EQUAL TO ZERO, NO MEMBER EXISTS.

    if (IP1.le.0 .or. IP2.le.0 .or. IP2-IP1.lt.0) goto 100

    !     FIND THE LOCATION OF THE FIRST COMMA BETWEEN IP1 AND IP2

    LCOMMA = INDEX(SETIN(IP1:IP2), ',')

    !     IF THERE IS NO COMMA, THEN THE MEMBER IS THE ENTIRE STRING.
    !     IF THERE IS A COMMA, THEN THE MEMBER IS THE STRING BETWEEN IP1
    !     AND THE LOCATION OF THE COMMA MINUS 1 (ASSUMING THAT THAT STRING
    !     WILL ALSO BE GREATER THAN ZERO).

    if (LCOMMA.eq.0) then
       LENONE = IP2-IP1+1
       ONEMEM = SETIN(IP1:IP2)
    else
       LENONE = LCOMMA-1
       IEND = LENONE+IP1-1
       if (LENONE.gt.0) then
          ONEMEM = SETIN(IP1:IEND)
       else
          LENONE = 0
          ONEMEM = ' '
       end if
    end if
    100 continue
    return
  end subroutine LB1MEM

end module LB1MEM_MOD
