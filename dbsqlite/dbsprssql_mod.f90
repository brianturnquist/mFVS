!==========================!
!   dbsqlite : dbsprssql   !
!==========================!
! DBSQLITE $Id$
! Checked home of DBSPRSSQL (MOD11d). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbsprssql.f90 keeps
! the legacy external procedure.
module DBSPRSSQL_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  implicit none
  private
  public :: DBSPRSSQL

contains

  subroutine DBSPRSSQL(ORIGSTR,LSCHED,KODE)
    use DBSCASE_MOD, only: DBSCASE
    use DBSPRS_MOD, only: DBSPRS
    use EVLDX_MOD, only: EVLDX
    use ALGKEY_MOD, only: ALGKEY
    use UPCASE_MOD, only: UPCASE
    use DB_STATE_MOD, only: CASEID
    use PLOT_MOD, only: MGMID, NPLT, DBCN
    use CONTRL_MOD, only: VARACD
    implicit none

    !     PURPOSE: TO PARSE OUT AND REPLACE EVENT MONITOR VARIABLES AND OTHER
    !              KEYWORDS THAT SHOULD BE WRAPPED BY % SIGNS IN THE SQL
    !              STATEMENT WITH THEIR VALUES
    !     AUTH: D. GAMMEL -- RMRS -- MARCH 2003
    !     INPUT: ORIGSTR  - STRING TO BE MODIFIED
    !            LSCHED   - SPECIFIES IF THIS IS A SCHEDULED EVENT OR NOT
    !            KODE     - RETURN KODE 0 - FAILED IN PARSING, 1 - OK

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(len=1) :: DELIMSTR
    character(LEN = *) :: ORIGSTR
    character(LEN = LEN(ORIGSTR)) :: STR
    character(LEN = LEN(ORIGSTR)) :: NEWSTR
    character(LEN = LEN(ORIGSTR)) :: TOKEN
    character(len=20) :: CTOK
    character(len=20) :: CMPUSTR
    integer :: KODE,I,IRETVAL,IRC
    real,dimension(1)::RVAL
    logical :: LSCHED

    STR = ORIGSTR
    DELIMSTR = '%'
    KODE = 1

    !     SEND STRING TO DBSPRS WITH DELIMITER
    call DBSPRS(TOKEN,STR,DELIMSTR)
    do while (LEN_TRIM(STR).gt.0)
       if (LEN_TRIM(ORIGSTR).ne.LEN_TRIM(TOKEN)) then
          !         FOUND A KEYWORD
          KODE = 0
          NEWSTR = TOKEN
          call DBSPRS(TOKEN,STR,DELIMSTR)
          do I = 1, LEN_TRIM(TOKEN)
             call UPCASE(TOKEN(I:I))
          end do
          !         REPLACE KEYWORD WITH VALUE
          select case(TRIM(TOKEN))
          case ('STANDID')
             call ADD_TEXT(NPLT)
             KODE = 1
          case ('MGMTID')
             call ADD_TEXT(MGMID)
             KODE = 1
          case ('STAND_CN')
             call ADD_TEXT(DBCN)
             KODE = 1
          case('VARIANT')
             NEWSTR = TRIM(NEWSTR)//VARACD
             KODE = 1
          case('FVSCASE')
             call DBSCASE(1)
             NEWSTR = TRIM(NEWSTR)//' '//CASEID
          case default
             if (LSCHED) then
                !               CHECK AGAINST COMPUTES AND OTHER EVENT MONITOR VARS
                CTOK = TOKEN
                call ALGKEY(CTOK,LEN_TRIM(CTOK),IRETVAL,IRC)
                if (IRC.eq.0) then
                   !                 FOUND THE TOKEN
                   call EVLDX(RVAL,1,IRETVAL,IRC)
                end if
                if (IRETVAL.eq.0) then
                   !                 THE VALUE IS DEFINED SO GRAB VALUE TO REPLACE STRIPPED TOKEN
                   KODE = 1
                   if (FLOAT(IFIX(RVAL(1))).ne.RVAL(1)) then
                      write(CMPUSTR,'(E14.7)')RVAL(1)
                   else
                      write(CMPUSTR,'(I8)')IFIX(RVAL(1))
                   end if
                   NEWSTR = TRIM(NEWSTR)//' '//TRIM(adjustl(CMPUSTR))
                else
                   KODE = 1
                   NEWSTR = TRIM(NEWSTR)//' NULL'
                end if
             else
                NEWSTR = TRIM(NEWSTR)//TRIM(TOKEN)
             end if
          end select
       end if
       ORIGSTR = TRIM(NEWSTR)//TRIM(STR)
       STR = ORIGSTR
       call DBSPRS(TOKEN,STR,DELIMSTR)
    end do

  contains

    ! Add a value to NEWSTR. Inside a single-quoted string, its quotes are doubled.
    subroutine ADD_TEXT(TEXT)
      character(len=*), intent(in) :: TEXT
      integer :: J
      logical :: QUOTED

      QUOTED = .false.
      do J = 1,LEN_TRIM(NEWSTR)
         if (NEWSTR(J:J).eq."'") QUOTED = .not.QUOTED
      end do
      if (TEXT.eq.' ') then
         NEWSTR = TRIM(NEWSTR)//'NULL'
      else if (QUOTED) then
         NEWSTR = TRIM(NEWSTR)//SQL_TEXT(TEXT)
      else
         NEWSTR = TRIM(NEWSTR)//TRIM(TEXT)
      end if
    end subroutine ADD_TEXT
  end subroutine DBSPRSSQL

end module DBSPRSSQL_MOD
