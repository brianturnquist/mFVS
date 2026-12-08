!=======================================!
!   dbsqlite : writer transaction scope  !
!=======================================!
! Use the BEGIN result to distinguish our batch from a caller's transaction.
! A failed batch releases only its own transaction. Each writer still
! prepares and finalizes its own statements.
module DB_TRANSACTION_MOD
  use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
  implicit none
  private
  public :: DB_BEGIN, DB_COMMIT, DB_ROLLBACK

  interface
     function fsql3_exec(DBREF,SQL) result(IRC) &
#ifdef CMPgcc
          &bind(c,name='fsql3_exec_')
#else
          &bind(c,name='FSQL3_EXEC')
#endif
       import :: c_int, c_char
       integer(c_int), intent(in) :: DBREF
       character(kind=c_char), intent(in) :: SQL(*)
       integer(c_int) :: IRC
     end function fsql3_exec
  end interface

contains

  logical function DB_BEGIN(DBREF)
    integer(c_int), intent(in) :: DBREF

    DB_BEGIN = fsql3_exec(DBREF,'Begin;'//c_null_char).eq.0
  end function DB_BEGIN

  integer function DB_COMMIT(DBREF,OWNS_TRANSACTION)
    integer(c_int), intent(in) :: DBREF
    logical, intent(in) :: OWNS_TRANSACTION

    DB_COMMIT = 0
    if (.not. OWNS_TRANSACTION) return
    DB_COMMIT = fsql3_exec(DBREF,'Commit;'//c_null_char)
    ! For example, a reader can prevent COMMIT from acquiring a write lock.
    if (DB_COMMIT.ne.0) call DB_ROLLBACK(DBREF,OWNS_TRANSACTION)
  end function DB_COMMIT

  subroutine DB_ROLLBACK(DBREF,OWNS_TRANSACTION)
    integer(c_int), intent(in) :: DBREF
    logical, intent(in) :: OWNS_TRANSACTION
    integer :: IRC

    if (OWNS_TRANSACTION) IRC = fsql3_exec(DBREF,'Rollback;'//c_null_char)
  end subroutine DB_ROLLBACK

end module DB_TRANSACTION_MOD
