program testify_says_hello
  use testify_m, only: testify

  implicit none

  type(testify) :: test1, test2, test3, all_tests
  logical :: write_org
  character(len=32) :: arg

  write_org = .false.

  if(command_argument_count() >= 1) then
     call get_command_argument(1, arg)
     if(trim(arg) == '--write-org') write_org = .true.
  end if

  if(write_org) call create_new_chat

  call chat("Hello from testify!", write_org = write_org)
  call chat("Here's what you can do with it:", write_org = write_org)

  call chat("Create a test with a meaningful name as follows:", write_org = write_org)
  call chat(" test1 = testify('2 + 3 = 5')", form = 'c', write_org = write_org)
  call chat("Assert as follows:", write_org = write_org)
  call chat(" call test1%assert(val = 2 + 3, ref = 5)", form = 'c', write_org = write_org)
  call chat("This creates the following output:", write_org = write_org)

  test1 = testify('2 + 3 = 5')
  call test1%assert(val = 2 + 3, ref = 5)

  call chat("2 + 3 = 5 =>  PASSED! :)", form = 'v', quiet = .true., write_org = write_org)

  call chat("You can get the status of this test with:", write_org = write_org)
  call chat(" test1%get_status()", form = 'c', write_org = write_org)
  call chat("This will return a logical which, in this case, is true.", write_org = write_org)

  call chat("You can pass in a tolerance for real arithmetic:", write_org = write_org)
  call chat(" test2 = testify('1.0 - 0.9 = 0.1 with tolerance 1.0e-7')", form = 'c', write_org = write_org)
  call chat(" call test2%assert(val = 1.0 - 0.9, ref = 0.1, tol = 1.0e-7)", form = 'c', write_org = write_org)
  call chat("This creates the following output:", write_org = write_org)

  test2 = testify('1.0 - 0.9 = 0.1 with tolerance 1.0e-7')
  call test2%assert(val = 1.0 - 0.9, ref = 0.1, tol = 1.0e-7)

  call chat("1.0 - 0.9 = 0.1 with tolerance 1.0e-7 =>  PASSED! :)", &
       form = 'v', quiet = .true., write_org = write_org)

  call chat("Your turn. Define test3 to do the same as test2 but with a tolerance 1.0e-8.", &
       write_org = write_org)
  call chat("You should get the following output:", write_org = write_org)

  test3 = testify("1.0 - 0.9 = 0.1 with tolerance 1.0e-8")
  call test3%assert(val = 1.0 - 0.9, ref = 0.1, tol = 1.0e-8)

  call chat("1.0 - 0.9 = 0.1 with tolerance 1.0e-8 =>  FAILED! :(", &
       form = 'v', quiet = .true., write_org = write_org)

  call chat("Instead of default precision, you can pass in any iso_fortran_env precision.", &
       write_org = write_org)
  call chat("Real tolerances (tol and rtol) accept any real precision and convert cleanly.", &
       write_org = write_org)

  call chat("You can combine individual tests with a '+' operator as follows:", &
       write_org = write_org)
  call chat(" all_tests = test1 + test2 + test3", form = 'c', write_org = write_org)
  call chat("Following this you can create a combined report by saying:", write_org = write_org)
  call chat(" call all_tests%report", form = 'c', write_org = write_org)
  call chat("This prints to screen a summary:", write_org = write_org)

  all_tests = test1 + test2 + test3
  call all_tests%report

  call chat("------>", form = 'v', quiet = .true., write_org = write_org)
  call chat("Total number of tests:   3", form = 'v', quiet = .true., write_org = write_org)
  call chat("Number of tests passed:  2", form = 'v', quiet = .true., write_org = write_org)
  call chat("Number of tests failed:  1", form = 'v', quiet = .true., write_org = write_org)
  call chat("<------", form = 'v', quiet = .true., write_org = write_org)

contains

  subroutine create_new_chat
    !! Create and initialize a fresh chat.org file.

    integer :: io
    logical :: file_exists
    character(len=*), parameter :: orgfile = 'chat.org'

    inquire(file = orgfile, exist = file_exists)

    if(.not. file_exists) then
       open(newunit = io, file = orgfile, status = 'new', &
            position = 'append', action = 'write')
    else
       open(newunit = io, file = orgfile, status = 'replace', &
            action = 'write')
    end if

    write(io, '(A)') '* Testify'
    close(io)
  end subroutine create_new_chat

  subroutine chat(string, form, quiet, write_org)
    !! Write sentences/code snippets to the terminal and optionally to chat.org.

    character(*), intent(in) :: string
    character, intent(in), optional :: form
    logical, intent(in), optional :: quiet
    logical, intent(in), optional :: write_org

    character(len=*), parameter :: orgfile = 'chat.org'
    logical :: file_exists, is_quiet, do_write_org
    integer :: io

    is_quiet = .false.
    if(present(quiet)) is_quiet = quiet

    do_write_org = .false.
    if(present(write_org)) do_write_org = write_org

    if(.not. is_quiet) write(*, '(A)') string

    if(.not. do_write_org) return

    inquire(file = orgfile, exist = file_exists)

    if(file_exists) then
       open(newunit = io, file = orgfile, status = 'old', &
            position = 'append', action = 'write')

       if(present(form)) then
          select case(form)
          case('c')
             write(io, '(A)') '#+BEGIN_SRC fortran'
             write(io, '(A)') '    ' // string
             write(io, '(A)') '#+END_SRC'
          case('v')
             write(io, '(A)')
             write(io, '(A)') '    ~' // string // '~'
             write(io, '(A)')
          case default
             write(io, '(A)')
             write(io, '(A)') '    ' // string
             write(io, '(A)')
          end select
       else
          write(io, '(A)')
          write(io, '(A)') '    ' // string
          write(io, '(A)')
       end if

       close(io)
    else
       error stop 'chat.org does not exist'
    end if
  end subroutine chat
end program testify_says_hello
