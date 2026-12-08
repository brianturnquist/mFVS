!===================================!
!   Process file opening keywords   !
!===================================!
! BASE $Id$
! Checked home of KEYOPN (MOD11c). Internal callers import it from this
! module, so the compiler checks their arguments; base/keyopn.f90 keeps the
! legacy external procedure.
module KEYOPN_MOD
  implicit none
  private
  public :: KEYOPN

contains

  subroutine KEYOPN (IREAD,RECORD,JOSTND,IRECNT,KEYWRD, &
       & ARRAY,KARD)
    use CMDLINE_MOD, only: fvsGetRtnCode
    use KEYDMP_MOD, only: KEYDMP
    use MYOPEN_MOD, only: MYOPEN
    use UNBLNK_MOD, only: UNBLNK
    use ERRGRO_MOD, only: ERRGRO
    implicit none

    !     PROCESSES THE OPEN KEYWORD.

    !     ARGUMENTS:
    !     IREAD =THE KEYWORD READER DATA SET REFERENCE NUMBER.
    !     RECORD=CHARACTER RECORD BUFFER.
    !     JOSTND=STANDARD OUTPUT FILE NUMBER.
    !     IRECNT=RECORD COUNTER NUMBER.
    !     KEYWRD=KEYWORD.
    !     ARRAY =PARAMETERS.
    !     KARD  =CHAR*10... THE FILEDS.

    ! Variables
    integer :: IRECNT,JOSTND,IREAD,IM,IUNIT,IZNUL,IS,IFORM,IRLEN,I,KODE
    integer :: IRTNCD
    real    :: ARRAY(12)
    character(len=*) :: RECORD
    character(len=10) :: KARD(12)
    character(len=8) :: KEYWRD
    character(len=7) :: CSTAT
    character(len=4) :: CFOUR
    character(len=3) :: EXTENSION
    IM = 0

    read (IREAD,'(A)',end = 80) RECORD
    IRECNT = IRECNT+1
    if (ARRAY(1).le.0.0) then
       call KEYDMP(JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO(.true.,4)
       return
    end if
    IUNIT = IFIX(ARRAY(1))
    if (ARRAY(2).eq.0) then
       IZNUL = 0
       CFOUR = 'ZERO'
    else
       IZNUL = 1
       CFOUR = 'NULL'
    end if
    IS = INT(ARRAY(3)+1.)
    if (IS.le.0.or.IS.gt.4) then
       call KEYDMP(JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
       call ERRGRO(.true.,4)
       return
    end if
    if (IS.eq.1) CSTAT = 'UNKNOWN'
    if (IS.eq.2) CSTAT = 'NEW'
    if (IS.eq.3) CSTAT = 'OLD'
    if (IS.eq.4) then
       CSTAT = 'FRESH'
       IS = 5
    end if
    if (ARRAY(4).gt.0) IM = INT(ARRAY(4))
    IFORM = 1
    if (ARRAY(5).gt.0) IFORM = 2
    if (IFORM .eq. 1 .and. IM .lt. 150) IM = 150
    call UNBLNK (RECORD,IRLEN)

    !  FORCE .KCP OR .ADD FILES TO USE IS=3 (CSTAT='OLD') SO OPEN ERROR
    !  IS GENERATED WHEN FILE DOES NOT EXIST

    EXTENSION = '   '
    do I = IRLEN,2,-1
       if (RECORD(I-1:I-1).eq. '.') then
          EXTENSION = RECORD(I:I+2)
          go to 10
       end if
    end do
    10 continue
    if ((EXTENSION.eq.'KCP').or.(EXTENSION.eq.'ADD'))IS = 3

    !     CALL MYOPEN TO OPEN THE FILE.  MACHINE SPECIFIC CODE IS IN MYOPEN

    call MYOPEN(IUNIT,RECORD,IS,IM,IZNUL,IFORM,1,0,KODE)

    write (JOSTND,40) KEYWRD,IUNIT,CFOUR,CSTAT,IM,IFORM, &
         & TRIM(RECORD(1:IRLEN))
    40 format (/,A8,'   DATA SET REFERENCE NUMBER = ',I5,'; BLANK=',A4, &
         & '; STATUS=',A7/T12, &
         & 'MAXIMUM RECORD LENGTH (IGNORED ON SOME MACHINES) =',I4, &
         & '; FILE FORM=',I2,' (1=FORMATTED, 2=UNFORMATTED)', &
         & /T12,'DATA SET NAME = ',A)

    if (((KODE.eq.1).and.(EXTENSION.eq.'KCP')).or. &
         & ((KODE.eq.1).and.(EXTENSION.eq.'ADD'))) then
       call ERRGRO(.true.,31)
    else if (KODE.eq.1) then
       write (JOSTND,50)
    end if
    50 format (/T12,'**********   OPEN FAILED   **********')
    return
    80 continue
    call ERRGRO(.false.,2)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    return
  end subroutine KEYOPN

end module KEYOPN_MOD
