program test_testify
  use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_negative_inf
  use, intrinsic :: iso_fortran_env, only: &
       i8 => int8, i16 => int16, i32 => int32, i64 => int64, &
       r32 => real32, r64 => real64, r128 => real128
  use testify_m, only: testify

  implicit none

  call test_cumulative_status_and_getters()
  call test_p0_safety_and_edge_cases()
  call test_p1_numerical_and_diagnostics()
  call test_p2_multirank_helpers_and_options()
  call test_p3_rename_and_compose()

  write(*, '(A)') 'All testify regression and feature checks passed!'

contains

  subroutine test_cumulative_status_and_getters()
    type(testify) :: scalar_test, array_test, passing_test, composed_test
    integer :: scratch_unit
    character(len=256) :: line1, line2

    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    ! Failing scalar assertion followed by passing scalar assertion:
    ! must report FAILED then PASSED, count 1/2 passed, and keep get_status() == .false.
    scalar_test = testify('scalar fail then pass', use_color = .false., unit = scratch_unit)

    call scalar_test%assert(val = 1, ref = 2)
    if(scalar_test%get_status()) error stop 'scalar_test should be .false. after failure'

    call scalar_test%assert(val = 2, ref = 2)
    if(scalar_test%get_status()) error stop 'scalar_test must stay .false. after later pass'
    if(scalar_test%get_test_count() /= 2) error stop 'scalar_test test_count should be 2'
    if(scalar_test%get_pass_count() /= 1) error stop 'scalar_test pass_count should be 1'
    if(scalar_test%get_fail_count() /= 1) error stop 'scalar_test fail_count should be 1'
    if(scalar_test%get_name() /= 'scalar fail then pass') error stop 'scalar_test get_name mismatch'

    rewind(scratch_unit)
    read(scratch_unit, '(A)') line1
    if(index(line1, 'FAILED! :(') == 0) error stop 'expected FAILED line first'
    read(scratch_unit, '(A)') line2 ! detail line
    if(index(line2, 'detail:') == 0) error stop 'expected detail line after failure'
    read(scratch_unit, '(A)') line2
    if(index(line2, 'PASSED! :)') == 0) error stop 'expected PASSED line second'

    close(scratch_unit)

    ! Same regression for array assertions.
    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    array_test = testify('array fail then pass', use_color = .false., unit = scratch_unit)

    call array_test%assert(val = [1.0_r64, 2.0_r64], ref = [1.0_r64, 3.0_r64], tol = 1.0e-12_r64)
    if(array_test%get_status()) error stop 'array_test should be .false. after failure'

    call array_test%assert(val = [1.0_r64, 2.0_r64], ref = [1.0_r64, 2.0_r64], tol = 1.0e-12_r64)
    if(array_test%get_status()) error stop 'array_test must stay .false. after later pass'
    if(array_test%get_test_count() /= 2) error stop 'array_test test_count should be 2'
    if(array_test%get_pass_count() /= 1) error stop 'array_test pass_count should be 1'
    if(array_test%get_fail_count() /= 1) error stop 'array_test fail_count should be 1'

    close(scratch_unit)

    ! All-passing sanity check + finalize() on passing suite (must not stop).
    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    passing_test = testify('all passing', use_color = .false., unit = scratch_unit)
    call passing_test%assert(val = 3 + 4, ref = 7)
    call passing_test%assert(val = [1, 2, 3], ref = [1, 2, 3])
    if(.not. passing_test%get_status()) error stop 'passing_test should be .true.'
    call passing_test%finalize()

    ! Composed suite keeps failure status and sums counts accurately.
    composed_test = passing_test + scalar_test + array_test
    if(composed_test%get_status()) error stop 'composed_test should be .false.'
    if(composed_test%get_test_count() /= 6) error stop 'composed_test test_count should be 6'
    if(composed_test%get_pass_count() /= 4) error stop 'composed_test pass_count should be 4'
    if(composed_test%get_fail_count() /= 2) error stop 'composed_test fail_count should be 2'

    close(scratch_unit)
  end subroutine test_cumulative_status_and_getters

  subroutine test_p0_safety_and_edge_cases()
    type(testify) :: t_default, t_empty, t_array(0), t_mismatch, t_composed
    real(r64) :: empty_a(0), empty_b(0)
    real(r32) :: empty_c(0)
    integer :: scratch_unit
    character(:), allocatable :: log_text

    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    ! P0.2: empty testify array constructor.
    t_empty = testify(t_array)
    if(.not. t_empty%get_status()) error stop 'empty testify_array should have .true. status'
    if(t_empty%get_test_count() /= 0) error stop 'empty testify_array should have 0 tests'
    if(t_empty%get_name() /= '') error stop 'empty testify_array should have empty name'

    ! P0.3: unallocated name on default-constructed testify must not crash on assert or compose.
    if(t_default%get_name() /= '<unnamed>') error stop 'default testify name should be <unnamed>'
    call t_default%assert_true(.true., msg = 'default object assert')
    if(.not. t_default%get_status()) error stop 'default testify assert_true failed'
    t_composed = t_default + t_empty
    if(t_composed%get_name() /= '<unnamed>; ') error stop 'composed default name mismatch'

    ! P0.1: size/shape/rank mismatch caught safely with diagnostic.
    t_mismatch = testify('shape and rank', use_color = .false., unit = scratch_unit)

    call t_mismatch%assert(val = [1, 2], ref = [1, 2, 3], msg = 'size mismatch')
    if(t_mismatch%get_status()) error stop 'size mismatch must fail'

    call t_mismatch%assert(val = reshape([1, 2, 3, 4], [2, 2]), ref = [1, 2, 3, 4], msg = 'rank mismatch')
    if(t_mismatch%get_fail_count() /= 2) error stop 'rank mismatch must fail'

    call t_mismatch%assert(val = reshape([1, 2, 3, 4, 5, 6], [2, 3]), &
         ref = reshape([1, 2, 3, 4, 5, 6], [3, 2]), msg = '2D shape mismatch')
    if(t_mismatch%get_fail_count() /= 3) error stop '2D shape mismatch must fail'

    ! Empty same-shape arrays pass; empty mismatched-type arrays fail.
    call t_mismatch%assert(val = empty_a, ref = empty_b, msg = 'empty arrays pass')
    if(t_mismatch%get_pass_count() /= 1) error stop 'empty matching arrays should pass'

    call t_mismatch%assert(val = empty_a, ref = empty_c, msg = 'empty mismatched kinds')
    if(t_mismatch%get_fail_count() /= 4) error stop 'empty mismatched kind arrays must fail'

    call read_all_lines(scratch_unit, log_text)
    if(index(log_text, 'shape mismatch') == 0) error stop 'missing shape mismatch diagnostic'
    if(index(log_text, 'rank mismatch') == 0) error stop 'missing rank mismatch diagnostic'
    if(index(log_text, 'type/kind mismatch') == 0) error stop 'missing empty array kind mismatch diagnostic'

    close(scratch_unit)
  end subroutine test_p0_safety_and_edge_cases

  subroutine test_p1_numerical_and_diagnostics()
    type(testify) :: t_pass, t_fail
    real(r64) :: nan64, inf64, ninf64
    complex(r64) :: z1, z2, z_inf
    integer :: scratch_unit
    character(:), allocatable :: log_text
    logical, parameter :: has_r128 = (r128 > 0) .and. (r128 /= r64) .and. (r128 /= r32)

    nan64 = ieee_value(0.0_r64, ieee_quiet_nan)
    inf64 = ieee_value(0.0_r64, ieee_positive_inf)
    ninf64 = ieee_value(0.0_r64, ieee_negative_inf)

    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    t_pass = testify('p1 passing', use_color = .false., unit = scratch_unit)

    ! All integer kinds, logical, character.
    call t_pass%assert(val = 1_i8, ref = 1_i8)
    call t_pass%assert(val = 2_i16, ref = 2_i16)
    call t_pass%assert(val = 3_i32, ref = 3_i32)
    call t_pass%assert(val = 4_i64, ref = 4_i64)
    call t_pass%assert(val = 'hello', ref = 'hello')

    ! P1.7: tol = 0.0 passes for equal values (<=), Inf == Inf passes with tol, rtol works.
    call t_pass%assert(val = 1.5_r64, ref = 1.5_r64, tol = 0.0_r64)
    call t_pass%assert(val = 1.5_r64, ref = 1.5_r64 + 1.0e-6_r64, tol = 1.0e-6_r64)
    call t_pass%assert(val = inf64, ref = inf64)
    call t_pass%assert(val = inf64, ref = inf64, tol = 1.0e-6_r64)
    call t_pass%assert(val = ninf64, ref = ninf64, tol = 1.0e-6_r64)
    call t_pass%assert(val = 1.0e8_r64 + 5.0_r64, ref = 1.0e8_r64, rtol = 1.0e-7_r64)

    ! P1.6: mixed real tolerance kinds (r32 tol for r64 val, r64 tol for r32 val).
    call t_pass%assert(val = 1.0_r64, ref = 1.0_r64 + 1.0e-7_r64, tol = 1.0e-6_r32)
    call t_pass%assert(val = 1.0_r32, ref = 1.0_r32 + 1.0e-6_r32, tol = 1.0e-5_r64)

    ! P1.8: complex Euclidean modulus and Inf equality.
    z1 = cmplx(1.0_r64, 1.0_r64, kind = r64)
    z2 = cmplx(0.0_r64, 0.0_r64, kind = r64)
    z_inf = cmplx(inf64, 2.0_r64, kind = r64)
    call t_pass%assert(val = z1, ref = z2, tol = 1.5_r64)
    call t_pass%assert(val = z_inf, ref = z_inf, tol = 1.0e-6_r64)

    ! P0.5: test r128 when distinct from r64.
    if(has_r128) then
       call t_pass%assert(val = 1.0_r128, ref = 1.0_r128 + 1.0e-20_r128, tol = 1.0e-18_r128)
       call t_pass%assert(val = cmplx(1.0_r128, 2.0_r128, kind = r128), &
            ref = cmplx(1.0_r128, 2.0_r128, kind = r128), tol = 0.0_r32)
    end if

    if(.not. t_pass%get_status()) error stop 't_pass had unexpected failure'

    close(scratch_unit)

    ! Failing edge cases and diagnostic messages.
    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    t_fail = testify('p1 failing', use_color = .false., unit = scratch_unit)

    ! NaN must fail both with and without tol.
    call t_fail%assert(val = nan64, ref = nan64, msg = 'nan exact')
    call t_fail%assert(val = nan64, ref = nan64, tol = 1.0_r64, msg = 'nan tol')

    ! +Inf vs -Inf must fail even with rtol > 0.
    call t_fail%assert(val = inf64, ref = ninf64, rtol = 1.0_r64, msg = 'inf vs -inf')

    ! Complex Euclidean modulus: |(1, 1) - (0, 0)| = sqrt(2) > 1.2 (box norm would have passed).
    call t_fail%assert(val = z1, ref = z2, tol = 1.2_r64, msg = 'complex modulus')

    ! Type/kind mismatch must fail with explicit diagnostic.
    call t_fail%assert(val = 1.0_r64, ref = 1.0_r32, msg = 'kind mismatch')

    ! Negative tol and NaN tol must fail with explicit diagnostic.
    call t_fail%assert(val = 1.0_r64, ref = 1.0_r64, tol = -1.0e-6_r64, msg = 'negative tol')
    call t_fail%assert(val = 1.0_r64, ref = 1.0_r64, tol = nan64, msg = 'nan tol arg')
    call t_fail%assert(val = 1, ref = 1, tol = 1.0_r64, msg = 'tol on int')

    if(t_fail%get_status()) error stop 't_fail should be .false.'
    if(t_fail%get_fail_count() /= 8) error stop 't_fail should have 8 failures'
    if(t_fail%get_pass_count() /= 0) error stop 't_fail should have 0 passes'

    call read_all_lines(scratch_unit, log_text)
    if(index(log_text, 'type/kind mismatch') == 0) error stop 'missing type/kind mismatch diagnostic'
    if(index(log_text, 'invalid tol') == 0) error stop 'missing invalid tol diagnostic'
    if(index(log_text, 'only supported for real and complex') == 0) error stop 'missing non-real tol diagnostic'

    close(scratch_unit)
  end subroutine test_p1_numerical_and_diagnostics

  subroutine test_p2_multirank_helpers_and_options()
    type(testify) :: t_ranks, t_quiet
    real(r64) :: a2(2, 3), b2(2, 3)
    integer :: a3(2, 2, 2), b3(2, 2, 2)
    integer :: a4(2, 1, 2, 1), b4(2, 1, 2, 1)
    character(len=3) :: s1(2), s2(2)
    integer :: scratch_unit
    character(:), allocatable :: log_text

    a2 = reshape([1.0_r64, 2.0_r64, 3.0_r64, 4.0_r64, 5.0_r64, 6.0_r64], [2, 3])
    b2 = a2
    a3 = reshape([1, 2, 3, 4, 5, 6, 7, 8], [2, 2, 2])
    b3 = a3
    a4 = reshape([10, 20, 30, 40], [2, 1, 2, 1])
    b4 = a4
    s1 = ['foo', 'bar']
    s2 = ['foo', 'bar']

    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    t_ranks = testify('multirank', use_color = .false., unit = scratch_unit)

    ! Passing 1D character, 2D, 3D, 4D arrays, plus assert_true / assert_false.
    call t_ranks%assert(val = s1, ref = s2, msg = '1D character')
    call t_ranks%assert(val = a2, ref = b2, tol = 1.0e-12_r64, msg = '2D exact')
    call t_ranks%assert(val = a3, ref = b3, msg = '3D exact')
    call t_ranks%assert(val = a4, ref = b4, msg = '4D exact')
    call t_ranks%assert_true(size(a2) == 6, msg = 'size is 6')
    call t_ranks%assert_false(any(a3 < 0), msg = 'all non-negative')

    if(.not. t_ranks%get_status()) error stop 'multirank passing checks failed'

    ! Failing 2D array: verify subscript (2, 2) and max_diff in diagnostic.
    b2(2, 2) = 10.0_r64
    call t_ranks%assert(val = a2, ref = b2, tol = 1.0e-12_r64, msg = '2D mismatch')
    if(t_ranks%get_status()) error stop '2D mismatch must fail'

    ! Failing 3D array: verify subscript (1, 2, 2).
    b3(1, 2, 2) = 99
    call t_ranks%assert(val = a3, ref = b3, msg = '3D mismatch')
    if(t_ranks%get_fail_count() /= 2) error stop '3D mismatch must fail'

    ! Failing 4D array: verify subscript (2, 1, 2, 1).
    b4(2, 1, 2, 1) = -1
    call t_ranks%assert(val = a4, ref = b4, msg = '4D mismatch')
    if(t_ranks%get_fail_count() /= 3) error stop '4D mismatch must fail'

    call read_all_lines(scratch_unit, log_text)
    if(index(log_text, '(2, 2)') == 0) error stop 'missing 2D subscript in diagnostic'
    if(index(log_text, 'max_diff =') == 0) error stop 'missing max_diff in 2D diagnostic'
    if(index(log_text, '(1, 2, 2)') == 0) error stop 'missing 3D subscript in diagnostic'
    if(index(log_text, '(2, 1, 2, 1)') == 0) error stop 'missing 4D subscript in diagnostic'
    if(index(log_text, achar(27)) /= 0) error stop 'ANSI escape found when use_color=.false.'

    close(scratch_unit)

    ! Verify only_failures=.true. suppresses PASSED output but emits FAILED output.
    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    t_quiet = testify('quiet suite', use_color = .false., only_failures = .true., unit = scratch_unit)
    call t_quiet%assert(val = 1, ref = 1, msg = 'should be hidden')
    call t_quiet%assert(val = 1, ref = 2, msg = 'should be shown')
    call t_quiet%report()

    call read_all_lines(scratch_unit, log_text)
    if(index(log_text, 'should be hidden') /= 0) error stop 'only_failures did not suppress passing test'
    if(index(log_text, 'should be shown') == 0) error stop 'only_failures hid failing test'
    if(index(log_text, 'Test suite:') == 0) error stop 'report missing test suite line'
    if(index(log_text, 'Overall status:') == 0) error stop 'report missing overall status line'

    close(scratch_unit)
  end subroutine test_p2_multirank_helpers_and_options

  subroutine test_p3_rename_and_compose()
    type(testify) :: t1, t2, combined
    integer :: scratch_unit

    open(newunit = scratch_unit, status = 'scratch', action = 'readwrite')

    t1 = testify('initial', use_color = .false., unit = scratch_unit)
    call t1%rename('renamed')
    if(t1%get_name() /= 'renamed') error stop 'rename did not update suite name'

    t2 = testify('second', use_color = .false., unit = scratch_unit)
    call t1%assert_true(.true.)
    call t2%assert_false(.false.)

    combined = testify([t1, t2])
    if(.not. combined%get_status()) error stop 'testify([t1, t2]) should pass'
    if(combined%get_test_count() /= 2) error stop 'testify([t1, t2]) count should be 2'
    if(combined%get_name() /= 'renamed; second') error stop 'testify([t1, t2]) name mismatch'
    call combined%stop_on_failure()

    close(scratch_unit)
  end subroutine test_p3_rename_and_compose

  subroutine read_all_lines(unit, content)
    integer, intent(in) :: unit
    character(:), allocatable, intent(out) :: content

    character(len=256) :: line
    integer :: ios

    content = ''
    rewind(unit)

    do
       read(unit, '(A)', iostat = ios) line
       if(ios /= 0) exit
       content = content // trim(line) // new_line('a')
    end do
  end subroutine read_all_lines
end program test_testify
