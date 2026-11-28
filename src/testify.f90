! Copyright (C) 2023 Nakib Haider Protik <nakib.haider.protik@gmail.com>
! This file is part of testify <https://github.com/nakib/testify>.
!
! testify is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! testify is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with testify. If not, see <http://www.gnu.org/licenses/>.
module testify_m
  !! Lightweight Fortran 2018 unit testing framework.

  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_is_nan, ieee_value, ieee_quiet_nan
  use, intrinsic :: iso_fortran_env, only: &
       i8 => int8, i16 => int16, i32 => int32, i64 => int64, &
       r32 => real32, r64 => real64, r128 => real128, &
       stdout_unit => output_unit

  implicit none

  private
  public :: testify

  logical, parameter :: has_r128 = (r128 > 0) .and. (r128 /= r64) .and. (r128 /= r32)
  integer, parameter :: r128_kind = merge(r128, r64, has_r128)
  character(*), parameter :: unnamed_label = '<unnamed>'

  type testify
     !! Accumulates assertion outcomes, counts, and formatting options for a test suite.
     character(:), private, allocatable :: name
     logical, private :: status = .true.
     integer, private :: test_count = 0
     integer, private :: pass_count = 0
     logical, private :: use_color = .true.
     logical, private :: only_failures = .false.
     integer, private :: output_unit = stdout_unit
   contains
     procedure, public :: rename => rename_test
     procedure, public :: report
     procedure, public :: stop_on_failure
     procedure, public :: finalize => stop_on_failure
     procedure, public :: get_status
     procedure, public :: get_name
     procedure, public :: get_test_count
     procedure, public :: get_pass_count
     procedure, public :: get_fail_count
     procedure, public :: assert => assert_any
     procedure, public :: assert_true
     procedure, public :: assert_false
     generic, public :: operator(+) => compose
     procedure, private :: compose
  end type testify

  interface testify
     module procedure testify_name
     module procedure testify_array
  end interface testify

contains

  pure function testify_name(name, use_color, unit, only_failures) result(test_object)
    !! Create a named test object with optional output settings.
    !! name Name of the test suite.
    !! use_color Enable ANSI color codes in output (default: .true.).
    !! unit Fortran I/O unit for output (default: output_unit).
    !! only_failures Suppress output for passing assertions (default: .false.).

    character(*), intent(in) :: name
    logical, intent(in), optional :: use_color
    integer, intent(in), optional :: unit
    logical, intent(in), optional :: only_failures

    type(testify) :: test_object

    test_object%name = name

    if(present(use_color)) test_object%use_color = use_color
    if(present(unit)) test_object%output_unit = unit
    if(present(only_failures)) test_object%only_failures = only_failures
  end function testify_name

  pure function testify_array(array) result(summed)
    !! Compose an array of testify objects into a single summary object.
    !! array Array of testify objects to combine.

    type(testify), intent(in) :: array(:)

    type(testify) :: summed
    integer :: itest

    if(size(array) == 0) then
       summed%name = ''
       return
    end if

    summed = array(1)

    do itest = 2, size(array)
       summed = summed + array(itest)
    end do
  end function testify_array

  pure function compose(self, other) result(composed)
    !! Combine two testify objects with the '+' operator.
    !! self First testify object.
    !! other Second testify object.

    class(testify), intent(in) :: self
    class(testify), intent(in) :: other

    type(testify) :: composed

    composed%name = self%get_name() // '; ' // other%get_name()
    composed%status = self%status .and. other%status
    composed%test_count = self%test_count + other%test_count
    composed%pass_count = self%pass_count + other%pass_count
    composed%use_color = self%use_color .and. other%use_color
    composed%only_failures = self%only_failures .or. other%only_failures
    composed%output_unit = self%output_unit
  end function compose

  pure subroutine rename_test(self, name)
    !! Rename the test suite.
    !! self Testify object to modify.
    !! name New name for the test suite.

    class(testify), intent(inout) :: self
    character(*), intent(in) :: name

    self%name = name
  end subroutine rename_test

  pure function get_name(self) result(name)
    !! Return the test suite name, or '<unnamed>' if not initialized.
    !! self Testify object.

    class(testify), intent(in) :: self

    character(:), allocatable :: name

    if(allocated(self%name)) then
       name = self%name
    else
       name = unnamed_label
    end if
  end function get_name

  pure logical function get_status(self)
    !! Return cumulative pass/fail status across all assertions.
    !! self Testify object.

    class(testify), intent(in) :: self

    get_status = self%status
  end function get_status

  pure integer function get_test_count(self)
    !! Return total number of executed assertions.
    !! self Testify object.

    class(testify), intent(in) :: self

    get_test_count = self%test_count
  end function get_test_count

  pure integer function get_pass_count(self)
    !! Return number of passed assertions.
    !! self Testify object.

    class(testify), intent(in) :: self

    get_pass_count = self%pass_count
  end function get_pass_count

  pure integer function get_fail_count(self)
    !! Return number of failed assertions.
    !! self Testify object.

    class(testify), intent(in) :: self

    get_fail_count = self%test_count - self%pass_count
  end function get_fail_count

  subroutine assert_true(self, cond, msg)
    !! Assert that a logical condition is .true.
    !! self Testify object.
    !! cond Logical condition to check.
    !! msg Optional per-assertion label.

    class(testify), intent(inout) :: self
    logical, intent(in) :: cond
    character(*), intent(in), optional :: msg

    call self%assert(val = cond, ref = .true., msg = msg)
  end subroutine assert_true

  subroutine assert_false(self, cond, msg)
    !! Assert that a logical condition is .false.
    !! self Testify object.
    !! cond Logical condition to check.
    !! msg Optional per-assertion label.

    class(testify), intent(inout) :: self
    logical, intent(in) :: cond
    character(*), intent(in), optional :: msg

    call self%assert(val = cond, ref = .false., msg = msg)
  end subroutine assert_false

  subroutine assert_any(self, val, ref, tol, rtol, msg)
    !! Assert equality between scalars or arrays of rank 1 through 4.
    !! self Testify object.
    !! val Computed value or array.
    !! ref Reference value or array.
    !! tol Optional absolute tolerance (real of any supported kind).
    !! rtol Optional relative tolerance (real of any supported kind).
    !! msg Optional per-assertion label.

    class(testify), intent(inout) :: self
    class(*), intent(in) :: val(..), ref(..)
    class(*), intent(in), optional :: tol, rtol
    character(*), intent(in), optional :: msg

    logical :: passed, has_tol, numeric_pair
    real(r128_kind) :: atol_val, rtol_val
    character(:), allocatable :: label, detail, val_type, ref_type, tol_err

    self%test_count = self%test_count + 1

    if(present(msg)) then
       label = self%get_name() // ': ' // msg
    else
       label = self%get_name()
    end if

    passed = .false.
    detail = ''

    ! Validate rank and shape before accessing elements.
    if(rank(val) /= rank(ref)) then
       detail = 'rank mismatch (actual rank = ' // int_to_str(rank(val)) // &
            ', expected rank = ' // int_to_str(rank(ref)) // ')'

       call record_result(self, label, passed, detail)
       return
    end if

    if(rank(val) > 0) then
       if(.not. all(shape(val) == shape(ref))) then
          detail = 'shape mismatch (actual shape = ' // format_int_vector(shape(val)) // &
               ', expected shape = ' // format_int_vector(shape(ref)) // ')'

          call record_result(self, label, passed, detail)
          return
       end if
    end if

    ! Validate dynamic types and kinds.
    val_type = type_name(val)
    ref_type = type_name(ref)

    if(val_type == 'unsupported' .or. ref_type == 'unsupported') then
       detail = 'unsupported type (actual: ' // val_type // ', expected: ' // ref_type // ')'

       call record_result(self, label, passed, detail)
       return
    end if

    if(val_type /= ref_type) then
       detail = 'type/kind mismatch (actual: ' // val_type // ', expected: ' // ref_type // ')'

       call record_result(self, label, passed, detail)
       return
    end if

    ! Validate and extract optional tolerances.
    has_tol = present(tol) .or. present(rtol)
    numeric_pair = is_real_or_complex_type(val_type)
    atol_val = 0.0_r128_kind
    rtol_val = 0.0_r128_kind

    if(has_tol) then
       if(.not. numeric_pair) then
          detail = 'tolerance is only supported for real and complex types (got ' // val_type // ')'

          call record_result(self, label, passed, detail)
          return
       end if

       if(present(tol)) then
          call extract_tolerance(tol, 'tol', atol_val, tol_err)

          if(len(tol_err) > 0) then
             call record_result(self, label, passed, tol_err)
             return
          end if
       end if

       if(present(rtol)) then
          call extract_tolerance(rtol, 'rtol', rtol_val, tol_err)

          if(len(tol_err) > 0) then
             call record_result(self, label, passed, tol_err)
             return
          end if
       end if
    end if

    ! Dispatch by rank for elementwise comparison.
    select rank(v => val)
    rank(0)
       select rank(r => ref)
       rank(0)
          passed = assert_elemental(v, r, has_tol, atol_val, rtol_val)

          if(.not. passed) then
             call scalar_failure_detail(v, r, numeric_pair, has_tol, atol_val, rtol_val, detail)
          end if
       end select

    rank(1)
       select rank(r => ref)
       rank(1)
          call evaluate_array_1d(v, r, numeric_pair, has_tol, atol_val, rtol_val, passed, detail)
       end select

    rank(2)
       select rank(r => ref)
       rank(2)
          call evaluate_array_2d(v, r, numeric_pair, has_tol, atol_val, rtol_val, passed, detail)
       end select

    rank(3)
       select rank(r => ref)
       rank(3)
          call evaluate_array_3d(v, r, numeric_pair, has_tol, atol_val, rtol_val, passed, detail)
       end select

    rank(4)
       select rank(r => ref)
       rank(4)
          call evaluate_array_4d(v, r, numeric_pair, has_tol, atol_val, rtol_val, passed, detail)
       end select

    rank default
       detail = 'unsupported array rank ' // int_to_str(rank(val)) // ' (supported ranks: 0-4)'
    end select

    call record_result(self, label, passed, detail)
  end subroutine assert_any

  subroutine record_result(self, label, passed, detail)
    !! Update cumulative test state and emit formatted output when enabled.
    !! self Testify object.
    !! label Display label for the assertion.
    !! passed Result of the current assertion.
    !! detail Optional diagnostic string for failures.

    class(testify), intent(inout) :: self
    character(*), intent(in) :: label
    logical, intent(in) :: passed
    character(*), intent(in) :: detail

    if(passed) self%pass_count = self%pass_count + 1
    self%status = self%status .and. passed

    if((.not. passed) .or. (.not. self%only_failures)) then
       call print_test_result(label, passed, self%use_color, self%output_unit, detail)
    end if
  end subroutine record_result

  pure subroutine evaluate_array_1d(val, ref, numeric_pair, has_tol, atol, rtol, passed, detail)
    !! Evaluate a rank-1 array assertion and populate mismatch details on failure.

    class(*), intent(in) :: val(:), ref(:)
    logical, intent(in) :: numeric_pair, has_tol
    real(r128_kind), intent(in) :: atol, rtol
    logical, intent(out) :: passed
    character(:), allocatable, intent(out) :: detail

    logical, allocatable :: mask(:)
    real(r128_kind), allocatable :: diffs(:)
    integer :: idx(1), n_fail
    real(r128_kind) :: max_diff
    logical :: has_nan_diff

    mask = assert_elemental(val, ref, has_tol, atol, rtol)
    passed = all(mask)

    if(passed) then
       detail = ''
       return
    end if

    n_fail = count(.not. mask)
    idx = findloc(mask, .false.)
    has_nan_diff = .false.
    max_diff = 0.0_r128_kind

    if(numeric_pair) then
       diffs = element_diff(val, ref)
       has_nan_diff = any(ieee_is_nan(diffs))
       if(.not. has_nan_diff) max_diff = maxval(diffs)
    end if

    call format_array_detail(n_fail, size(val), idx, val(idx(1)), ref(idx(1)), &
         numeric_pair, has_nan_diff, max_diff, detail)
  end subroutine evaluate_array_1d

  pure subroutine evaluate_array_2d(val, ref, numeric_pair, has_tol, atol, rtol, passed, detail)
    !! Evaluate a rank-2 array assertion and populate mismatch details on failure.

    class(*), intent(in) :: val(:, :), ref(:, :)
    logical, intent(in) :: numeric_pair, has_tol
    real(r128_kind), intent(in) :: atol, rtol
    logical, intent(out) :: passed
    character(:), allocatable, intent(out) :: detail

    logical, allocatable :: mask(:, :)
    real(r128_kind), allocatable :: diffs(:, :)
    integer :: idx(2), n_fail
    real(r128_kind) :: max_diff
    logical :: has_nan_diff

    mask = assert_elemental(val, ref, has_tol, atol, rtol)
    passed = all(mask)

    if(passed) then
       detail = ''
       return
    end if

    n_fail = count(.not. mask)
    idx = findloc(mask, .false.)
    has_nan_diff = .false.
    max_diff = 0.0_r128_kind

    if(numeric_pair) then
       diffs = element_diff(val, ref)
       has_nan_diff = any(ieee_is_nan(diffs))
       if(.not. has_nan_diff) max_diff = maxval(diffs)
    end if

    call format_array_detail(n_fail, size(val), idx, val(idx(1), idx(2)), ref(idx(1), idx(2)), &
         numeric_pair, has_nan_diff, max_diff, detail)
  end subroutine evaluate_array_2d

  pure subroutine evaluate_array_3d(val, ref, numeric_pair, has_tol, atol, rtol, passed, detail)
    !! Evaluate a rank-3 array assertion and populate mismatch details on failure.

    class(*), intent(in) :: val(:, :, :), ref(:, :, :)
    logical, intent(in) :: numeric_pair, has_tol
    real(r128_kind), intent(in) :: atol, rtol
    logical, intent(out) :: passed
    character(:), allocatable, intent(out) :: detail

    logical, allocatable :: mask(:, :, :)
    real(r128_kind), allocatable :: diffs(:, :, :)
    integer :: idx(3), n_fail
    real(r128_kind) :: max_diff
    logical :: has_nan_diff

    mask = assert_elemental(val, ref, has_tol, atol, rtol)
    passed = all(mask)

    if(passed) then
       detail = ''
       return
    end if

    n_fail = count(.not. mask)
    idx = findloc(mask, .false.)
    has_nan_diff = .false.
    max_diff = 0.0_r128_kind

    if(numeric_pair) then
       diffs = element_diff(val, ref)
       has_nan_diff = any(ieee_is_nan(diffs))
       if(.not. has_nan_diff) max_diff = maxval(diffs)
    end if

    call format_array_detail(n_fail, size(val), idx, &
         val(idx(1), idx(2), idx(3)), ref(idx(1), idx(2), idx(3)), &
         numeric_pair, has_nan_diff, max_diff, detail)
  end subroutine evaluate_array_3d

  pure subroutine evaluate_array_4d(val, ref, numeric_pair, has_tol, atol, rtol, passed, detail)
    !! Evaluate a rank-4 array assertion and populate mismatch details on failure.

    class(*), intent(in) :: val(:, :, :, :), ref(:, :, :, :)
    logical, intent(in) :: numeric_pair, has_tol
    real(r128_kind), intent(in) :: atol, rtol
    logical, intent(out) :: passed
    character(:), allocatable, intent(out) :: detail

    logical, allocatable :: mask(:, :, :, :)
    real(r128_kind), allocatable :: diffs(:, :, :, :)
    integer :: idx(4), n_fail
    real(r128_kind) :: max_diff
    logical :: has_nan_diff

    mask = assert_elemental(val, ref, has_tol, atol, rtol)
    passed = all(mask)

    if(passed) then
       detail = ''
       return
    end if

    n_fail = count(.not. mask)
    idx = findloc(mask, .false.)
    has_nan_diff = .false.
    max_diff = 0.0_r128_kind

    if(numeric_pair) then
       diffs = element_diff(val, ref)
       has_nan_diff = any(ieee_is_nan(diffs))
       if(.not. has_nan_diff) max_diff = maxval(diffs)
    end if

    call format_array_detail(n_fail, size(val), idx, &
         val(idx(1), idx(2), idx(3), idx(4)), ref(idx(1), idx(2), idx(3), idx(4)), &
         numeric_pair, has_nan_diff, max_diff, detail)
  end subroutine evaluate_array_4d

  pure elemental logical function assert_elemental(val, ref, has_tol, atol, rtol)
    !! Elementwise comparison of two scalar values with optional tolerances.
    !! val Computed scalar value.
    !! ref Reference scalar value.
    !! has_tol Whether absolute and/or relative tolerance comparison is active.
    !! atol Non-negative absolute tolerance.
    !! rtol Non-negative relative tolerance.

    class(*), intent(in) :: val, ref
    logical, intent(in) :: has_tol
    real(r128_kind), intent(in) :: atol, rtol

    real(r32) :: atol_r32, rtol_r32
    real(r64) :: atol_r64, rtol_r64

    assert_elemental = .false.

    select type(val)
    type is(logical)
       select type(ref)
       type is(logical)
          assert_elemental = val .eqv. ref
       end select

    type is(character(*))
       select type(ref)
       type is(character(*))
          assert_elemental = val == ref
       end select

    type is(integer(i8))
       select type(ref)
       type is(integer(i8))
          assert_elemental = val == ref
       end select

    type is(integer(i16))
       select type(ref)
       type is(integer(i16))
          assert_elemental = val == ref
       end select

    type is(integer(i32))
       select type(ref)
       type is(integer(i32))
          assert_elemental = val == ref
       end select

    type is(integer(i64))
       select type(ref)
       type is(integer(i64))
          assert_elemental = val == ref
       end select

    type is(real(r32))
       select type(ref)
       type is(real(r32))
          if(exact_equal_r32(val, ref)) then
             assert_elemental = .true.
          else if(has_tol .and. ieee_is_finite(val) .and. ieee_is_finite(ref)) then
             atol_r32 = cast_to_r32(atol)
             rtol_r32 = cast_to_r32(rtol)
             assert_elemental = abs(val - ref) <= atol_r32 + rtol_r32*abs(ref)
          end if
       end select

    type is(real(r64))
       select type(ref)
       type is(real(r64))
          if(exact_equal_r64(val, ref)) then
             assert_elemental = .true.
          else if(has_tol .and. ieee_is_finite(val) .and. ieee_is_finite(ref)) then
             atol_r64 = cast_to_r64(atol)
             rtol_r64 = cast_to_r64(rtol)
             assert_elemental = abs(val - ref) <= atol_r64 + rtol_r64*abs(ref)
          end if
       end select

    type is(complex(r32))
       select type(ref)
       type is(complex(r32))
          if(exact_equal_r32(real(val, r32), real(ref, r32)) .and. &
               exact_equal_r32(aimag(val), aimag(ref))) then
             assert_elemental = .true.
          else if(has_tol .and. &
               ieee_is_finite(real(val, r32)) .and. ieee_is_finite(aimag(val)) .and. &
               ieee_is_finite(real(ref, r32)) .and. ieee_is_finite(aimag(ref))) then
             atol_r32 = cast_to_r32(atol)
             rtol_r32 = cast_to_r32(rtol)
             assert_elemental = abs(val - ref) <= atol_r32 + rtol_r32*abs(ref)
          end if
       end select

    type is(complex(r64))
       select type(ref)
       type is(complex(r64))
          if(exact_equal_r64(real(val, r64), real(ref, r64)) .and. &
               exact_equal_r64(aimag(val), aimag(ref))) then
             assert_elemental = .true.
          else if(has_tol .and. &
               ieee_is_finite(real(val, r64)) .and. ieee_is_finite(aimag(val)) .and. &
               ieee_is_finite(real(ref, r64)) .and. ieee_is_finite(aimag(ref))) then
             atol_r64 = cast_to_r64(atol)
             rtol_r64 = cast_to_r64(rtol)
             assert_elemental = abs(val - ref) <= atol_r64 + rtol_r64*abs(ref)
          end if
       end select

    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             select type(ref)
             type is(real(r128_kind))
                if(exact_equal_r128(val, ref)) then
                   assert_elemental = .true.
                else if(has_tol .and. ieee_is_finite(val) .and. ieee_is_finite(ref)) then
                   assert_elemental = abs(val - ref) <= atol + rtol*abs(ref)
                end if
             end select

          type is(complex(r128_kind))
             select type(ref)
             type is(complex(r128_kind))
                if(exact_equal_r128(real(val, r128_kind), real(ref, r128_kind)) .and. &
                     exact_equal_r128(aimag(val), aimag(ref))) then
                   assert_elemental = .true.
                else if(has_tol .and. &
                     ieee_is_finite(real(val, r128_kind)) .and. ieee_is_finite(aimag(val)) .and. &
                     ieee_is_finite(real(ref, r128_kind)) .and. ieee_is_finite(aimag(ref))) then
                   assert_elemental = abs(val - ref) <= atol + rtol*abs(ref)
                end if
             end select
          end select
       end if
    end select
  end function assert_elemental

  pure elemental real(r128_kind) function element_diff(val, ref)
    !! Compute Euclidean absolute difference between real or complex elements.

    class(*), intent(in) :: val, ref

    element_diff = 0.0_r128_kind

    select type(val)
    type is(real(r32))
       select type(ref)
       type is(real(r32))
          if(ieee_is_nan(val) .or. ieee_is_nan(ref)) then
             element_diff = ieee_value(0.0_r128_kind, ieee_quiet_nan)
          else if(.not. exact_equal_r32(val, ref)) then
             element_diff = abs(real(val, r128_kind) - real(ref, r128_kind))
          end if
       end select

    type is(real(r64))
       select type(ref)
       type is(real(r64))
          if(ieee_is_nan(val) .or. ieee_is_nan(ref)) then
             element_diff = ieee_value(0.0_r128_kind, ieee_quiet_nan)
          else if(.not. exact_equal_r64(val, ref)) then
             element_diff = abs(real(val, r128_kind) - real(ref, r128_kind))
          end if
       end select

    type is(complex(r32))
       select type(ref)
       type is(complex(r32))
          if(ieee_is_nan(real(val, r32)) .or. ieee_is_nan(aimag(val)) .or. &
               ieee_is_nan(real(ref, r32)) .or. ieee_is_nan(aimag(ref))) then
             element_diff = ieee_value(0.0_r128_kind, ieee_quiet_nan)
          else if(.not. (exact_equal_r32(real(val, r32), real(ref, r32)) .and. &
               exact_equal_r32(aimag(val), aimag(ref)))) then
             element_diff = abs( &
                  cmplx(real(val, r128_kind), real(aimag(val), r128_kind), kind = r128_kind) - &
                  cmplx(real(ref, r128_kind), real(aimag(ref), r128_kind), kind = r128_kind))
          end if
       end select

    type is(complex(r64))
       select type(ref)
       type is(complex(r64))
          if(ieee_is_nan(real(val, r64)) .or. ieee_is_nan(aimag(val)) .or. &
               ieee_is_nan(real(ref, r64)) .or. ieee_is_nan(aimag(ref))) then
             element_diff = ieee_value(0.0_r128_kind, ieee_quiet_nan)
          else if(.not. (exact_equal_r64(real(val, r64), real(ref, r64)) .and. &
               exact_equal_r64(aimag(val), aimag(ref)))) then
             element_diff = abs( &
                  cmplx(real(val, r128_kind), real(aimag(val), r128_kind), kind = r128_kind) - &
                  cmplx(real(ref, r128_kind), real(aimag(ref), r128_kind), kind = r128_kind))
          end if
       end select

    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             select type(ref)
             type is(real(r128_kind))
                if(ieee_is_nan(val) .or. ieee_is_nan(ref)) then
                   element_diff = ieee_value(0.0_r128_kind, ieee_quiet_nan)
                else if(.not. exact_equal_r128(val, ref)) then
                   element_diff = abs(val - ref)
                end if
             end select

          type is(complex(r128_kind))
             select type(ref)
             type is(complex(r128_kind))
                if(ieee_is_nan(real(val, r128_kind)) .or. ieee_is_nan(aimag(val)) .or. &
                     ieee_is_nan(real(ref, r128_kind)) .or. ieee_is_nan(aimag(ref))) then
                   element_diff = ieee_value(0.0_r128_kind, ieee_quiet_nan)
                else if(.not. (exact_equal_r128(real(val, r128_kind), real(ref, r128_kind)) .and. &
                     exact_equal_r128(aimag(val), aimag(ref)))) then
                   element_diff = abs(val - ref)
                end if
             end select
          end select
       end if
    end select
  end function element_diff

  pure elemental logical function exact_equal_r32(a, b)
    !! IEEE-safe exact equality check for real(r32) without triggering -Wcompare-reals.

    real(r32), intent(in) :: a, b

    if(ieee_is_nan(a) .or. ieee_is_nan(b)) then
       exact_equal_r32 = .false.
    else
       exact_equal_r32 = (a <= b) .and. (a >= b)
    end if
  end function exact_equal_r32

  pure elemental logical function exact_equal_r64(a, b)
    !! IEEE-safe exact equality check for real(r64) without triggering -Wcompare-reals.

    real(r64), intent(in) :: a, b

    if(ieee_is_nan(a) .or. ieee_is_nan(b)) then
       exact_equal_r64 = .false.
    else
       exact_equal_r64 = (a <= b) .and. (a >= b)
    end if
  end function exact_equal_r64

  pure elemental logical function exact_equal_r128(a, b)
    !! IEEE-safe exact equality check for real(r128_kind) without triggering -Wcompare-reals.

    real(r128_kind), intent(in) :: a, b

    if(ieee_is_nan(a) .or. ieee_is_nan(b)) then
       exact_equal_r128 = .false.
    else
       exact_equal_r128 = (a <= b) .and. (a >= b)
    end if
  end function exact_equal_r128

  pure elemental real(r32) function cast_to_r32(x)
    !! Safely cast a non-negative tolerance to real(r32) without overflow.

    real(r128_kind), intent(in) :: x

    if(x >= real(huge(0.0_r32), r128_kind)) then
       cast_to_r32 = huge(0.0_r32)
    else
       cast_to_r32 = real(x, r32)
    end if
  end function cast_to_r32

  pure elemental real(r64) function cast_to_r64(x)
    !! Safely cast a non-negative tolerance to real(r64) without overflow.

    real(r128_kind), intent(in) :: x

    if(x >= real(huge(0.0_r64), r128_kind)) then
       cast_to_r64 = huge(0.0_r64)
    else
       cast_to_r64 = real(x, r64)
    end if
  end function cast_to_r64

  pure subroutine extract_tolerance(tol_arg, arg_name, tol_val, err_msg)
    !! Validate and convert a polymorphic real tolerance argument to r128_kind.

    class(*), intent(in) :: tol_arg
    character(*), intent(in) :: arg_name
    real(r128_kind), intent(out) :: tol_val
    character(:), allocatable, intent(out) :: err_msg

    logical :: valid_type

    tol_val = 0.0_r128_kind
    err_msg = ''
    valid_type = .false.

    select type(tol_arg)
    type is(real(r32))
       tol_val = real(tol_arg, r128_kind)
       valid_type = .true.
    type is(real(r64))
       tol_val = real(tol_arg, r128_kind)
       valid_type = .true.
    class default
       if(has_r128) then
          select type(tol_arg)
          type is(real(r128_kind))
             tol_val = tol_arg
             valid_type = .true.
          end select
       end if
    end select

    if(.not. valid_type) then
       err_msg = 'invalid ' // arg_name // ' type (expected real, got ' // &
            type_name(tol_arg) // ')'
       return
    end if

    if(ieee_is_nan(tol_val)) then
       err_msg = 'invalid ' // arg_name // ' (NaN)'
    else if(tol_val < 0.0_r128_kind) then
       err_msg = 'invalid ' // arg_name // ' (' // real_to_str(tol_val) // ' < 0)'
    end if
  end subroutine extract_tolerance

  pure function type_name(val) result(name)
    !! Return a human-readable type/kind string for a scalar or assumed-rank value.

    class(*), intent(in) :: val(..)

    character(:), allocatable :: name

    select rank(v => val)
    rank(0)
       name = scalar_type_name(v)
    rank(1)
       if(size(v) > 0) then
          name = scalar_type_name(v(1))
       else
          name = empty_type_name_1d(v)
       end if
    rank(2)
       if(size(v) > 0) then
          name = scalar_type_name(v(1, 1))
       else
          name = empty_type_name_2d(v)
       end if
    rank(3)
       if(size(v) > 0) then
          name = scalar_type_name(v(1, 1, 1))
       else
          name = empty_type_name_3d(v)
       end if
    rank(4)
       if(size(v) > 0) then
          name = scalar_type_name(v(1, 1, 1, 1))
       else
          name = empty_type_name_4d(v)
       end if
    rank default
       name = 'unsupported'
    end select
  end function type_name

  pure function scalar_type_name(val) result(name)
    !! Return a human-readable type/kind string for a scalar polymorphic value.

    class(*), intent(in) :: val

    character(:), allocatable :: name

    select type(val)
    type is(logical)
       name = 'logical'
    type is(character(*))
       name = 'character'
    type is(integer(i8))
       name = 'integer(int8)'
    type is(integer(i16))
       name = 'integer(int16)'
    type is(integer(i32))
       name = 'integer(int32)'
    type is(integer(i64))
       name = 'integer(int64)'
    type is(real(r32))
       name = 'real(real32)'
    type is(real(r64))
       name = 'real(real64)'
    type is(complex(r32))
       name = 'complex(real32)'
    type is(complex(r64))
       name = 'complex(real64)'
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             name = 'real(real128)'
          type is(complex(r128_kind))
             name = 'complex(real128)'
          class default
             name = 'unsupported'
          end select
       else
          name = 'unsupported'
       end if
    end select
  end function scalar_type_name

  pure function empty_type_name_1d(val) result(name)
    !! Return type/kind string for a zero-size rank-1 polymorphic array.

    class(*), intent(in) :: val(:)

    character(:), allocatable :: name

    select type(val)
    type is(logical)
       name = 'logical'
    type is(character(*))
       name = 'character'
    type is(integer(i8))
       name = 'integer(int8)'
    type is(integer(i16))
       name = 'integer(int16)'
    type is(integer(i32))
       name = 'integer(int32)'
    type is(integer(i64))
       name = 'integer(int64)'
    type is(real(r32))
       name = 'real(real32)'
    type is(real(r64))
       name = 'real(real64)'
    type is(complex(r32))
       name = 'complex(real32)'
    type is(complex(r64))
       name = 'complex(real64)'
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             name = 'real(real128)'
          type is(complex(r128_kind))
             name = 'complex(real128)'
          class default
             name = 'unsupported'
          end select
       else
          name = 'unsupported'
       end if
    end select
  end function empty_type_name_1d

  pure function empty_type_name_2d(val) result(name)
    !! Return type/kind string for a zero-size rank-2 polymorphic array.

    class(*), intent(in) :: val(:, :)

    character(:), allocatable :: name

    select type(val)
    type is(logical)
       name = 'logical'
    type is(character(*))
       name = 'character'
    type is(integer(i8))
       name = 'integer(int8)'
    type is(integer(i16))
       name = 'integer(int16)'
    type is(integer(i32))
       name = 'integer(int32)'
    type is(integer(i64))
       name = 'integer(int64)'
    type is(real(r32))
       name = 'real(real32)'
    type is(real(r64))
       name = 'real(real64)'
    type is(complex(r32))
       name = 'complex(real32)'
    type is(complex(r64))
       name = 'complex(real64)'
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             name = 'real(real128)'
          type is(complex(r128_kind))
             name = 'complex(real128)'
          class default
             name = 'unsupported'
          end select
       else
          name = 'unsupported'
       end if
    end select
  end function empty_type_name_2d

  pure function empty_type_name_3d(val) result(name)
    !! Return type/kind string for a zero-size rank-3 polymorphic array.

    class(*), intent(in) :: val(:, :, :)

    character(:), allocatable :: name

    select type(val)
    type is(logical)
       name = 'logical'
    type is(character(*))
       name = 'character'
    type is(integer(i8))
       name = 'integer(int8)'
    type is(integer(i16))
       name = 'integer(int16)'
    type is(integer(i32))
       name = 'integer(int32)'
    type is(integer(i64))
       name = 'integer(int64)'
    type is(real(r32))
       name = 'real(real32)'
    type is(real(r64))
       name = 'real(real64)'
    type is(complex(r32))
       name = 'complex(real32)'
    type is(complex(r64))
       name = 'complex(real64)'
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             name = 'real(real128)'
          type is(complex(r128_kind))
             name = 'complex(real128)'
          class default
             name = 'unsupported'
          end select
       else
          name = 'unsupported'
       end if
    end select
  end function empty_type_name_3d

  pure function empty_type_name_4d(val) result(name)
    !! Return type/kind string for a zero-size rank-4 polymorphic array.

    class(*), intent(in) :: val(:, :, :, :)

    character(:), allocatable :: name

    select type(val)
    type is(logical)
       name = 'logical'
    type is(character(*))
       name = 'character'
    type is(integer(i8))
       name = 'integer(int8)'
    type is(integer(i16))
       name = 'integer(int16)'
    type is(integer(i32))
       name = 'integer(int32)'
    type is(integer(i64))
       name = 'integer(int64)'
    type is(real(r32))
       name = 'real(real32)'
    type is(real(r64))
       name = 'real(real64)'
    type is(complex(r32))
       name = 'complex(real32)'
    type is(complex(r64))
       name = 'complex(real64)'
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             name = 'real(real128)'
          type is(complex(r128_kind))
             name = 'complex(real128)'
          class default
             name = 'unsupported'
          end select
       else
          name = 'unsupported'
       end if
    end select
  end function empty_type_name_4d

  pure logical function is_real_or_complex_type(tname)
    !! Return .true. when a type name denotes a supported real or complex type.

    character(*), intent(in) :: tname

    is_real_or_complex_type = .false.

    if(len(tname) >= 4) then
       if(tname(1:4) == 'real') is_real_or_complex_type = .true.
    end if

    if(len(tname) >= 7) then
       if(tname(1:7) == 'complex') is_real_or_complex_type = .true.
    end if
  end function is_real_or_complex_type

  pure subroutine scalar_failure_detail(val, ref, numeric_pair, has_tol, atol, rtol, detail)
    !! Format an actionable diagnostic string for a failed scalar assertion.

    class(*), intent(in) :: val, ref
    logical, intent(in) :: numeric_pair, has_tol
    real(r128_kind), intent(in) :: atol, rtol
    character(:), allocatable, intent(out) :: detail

    real(r128_kind) :: diff, ref_mag, bound

    detail = 'actual = ' // format_scalar(val) // ', expected = ' // format_scalar(ref)

    if(.not. numeric_pair) return

    diff = element_diff(val, ref)

    if(ieee_is_nan(diff)) then
       detail = detail // ', diff = NaN'
    else
       detail = detail // ', diff = ' // real_to_str(diff)
    end if

    if(has_tol) then
       ref_mag = scalar_magnitude(ref)

       if(ieee_is_finite(ref_mag)) then
          bound = atol + rtol*ref_mag
          detail = detail // ', bound = ' // real_to_str(bound)
       else
          detail = detail // ', tol = ' // real_to_str(atol) // ', rtol = ' // real_to_str(rtol)
       end if
    end if
  end subroutine scalar_failure_detail

  pure subroutine format_array_detail(n_fail, n_total, idx, val_first, ref_first, &
       numeric_pair, has_nan_diff, max_diff, detail)
    !! Format an actionable diagnostic string for a failed array assertion.

    integer, intent(in) :: n_fail, n_total, idx(:)
    class(*), intent(in) :: val_first, ref_first
    logical, intent(in) :: numeric_pair, has_nan_diff
    real(r128_kind), intent(in) :: max_diff
    character(:), allocatable, intent(out) :: detail

    detail = int_to_str(n_fail) // '/' // int_to_str(n_total) // &
         ' elements failed; first mismatch at ' // format_subscript(idx) // &
         ': actual = ' // format_scalar(val_first) // &
         ', expected = ' // format_scalar(ref_first)

    if(numeric_pair) then
       if(has_nan_diff) then
          detail = detail // ', max_diff = NaN'
       else
          detail = detail // ', max_diff = ' // real_to_str(max_diff)
       end if
    end if
  end subroutine format_array_detail

  pure real(r128_kind) function scalar_magnitude(val)
    !! Return |val| in r128_kind for supported real or complex scalar types.

    class(*), intent(in) :: val

    scalar_magnitude = 0.0_r128_kind

    select type(val)
    type is(real(r32))
       scalar_magnitude = abs(real(val, r128_kind))
    type is(real(r64))
       scalar_magnitude = abs(real(val, r128_kind))
    type is(complex(r32))
       scalar_magnitude = abs(cmplx(real(val, r128_kind), real(aimag(val), r128_kind), kind = r128_kind))
    type is(complex(r64))
       scalar_magnitude = abs(cmplx(real(val, r128_kind), real(aimag(val), r128_kind), kind = r128_kind))
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             scalar_magnitude = abs(val)
          type is(complex(r128_kind))
             scalar_magnitude = abs(val)
          end select
       end if
    end select
  end function scalar_magnitude

  pure function format_scalar(val) result(text)
    !! Format a scalar value into a compact string for diagnostics.

    class(*), intent(in) :: val

    character(:), allocatable :: text
    character(len=128) :: buf

    select type(val)
    type is(logical)
       write(buf, '(L1)') val
       text = trim(buf)
    type is(character(*))
       text = '"' // val // '"'
    type is(integer(i8))
       write(buf, '(I0)') val
       text = trim(buf)
    type is(integer(i16))
       write(buf, '(I0)') val
       text = trim(buf)
    type is(integer(i32))
       write(buf, '(I0)') val
       text = trim(buf)
    type is(integer(i64))
       write(buf, '(I0)') val
       text = trim(buf)
    type is(real(r32))
       write(buf, '(G0)') val
       text = trim(buf)
    type is(real(r64))
       write(buf, '(G0)') val
       text = trim(buf)
    type is(complex(r32))
       write(buf, '("(", G0, ", ", G0, ")")') real(val, r32), aimag(val)
       text = trim(buf)
    type is(complex(r64))
       write(buf, '("(", G0, ", ", G0, ")")') real(val, r64), aimag(val)
       text = trim(buf)
    class default
       if(has_r128) then
          select type(val)
          type is(real(r128_kind))
             write(buf, '(G0)') val
             text = trim(buf)
          type is(complex(r128_kind))
             write(buf, '("(", G0, ", ", G0, ")")') real(val, r128_kind), aimag(val)
             text = trim(buf)
          class default
             text = '<unsupported>'
          end select
       else
          text = '<unsupported>'
       end if
    end select
  end function format_scalar

  pure function int_to_str(val) result(text)
    !! Format a default integer as a compact string.

    integer, intent(in) :: val

    character(:), allocatable :: text
    character(len=32) :: buf

    write(buf, '(I0)') val
    text = trim(buf)
  end function int_to_str

  pure function real_to_str(val) result(text)
    !! Format a real(r128_kind) value as a compact string.

    real(r128_kind), intent(in) :: val

    character(:), allocatable :: text
    character(len=64) :: buf

    write(buf, '(G0.7)') val
    text = trim(buf)
  end function real_to_str

  pure function format_int_vector(vec) result(text)
    !! Format an integer vector as '[d1, d2, ...]'.

    integer, intent(in) :: vec(:)

    character(:), allocatable :: text
    integer :: i

    text = '['

    do i = 1, size(vec)
       if(i > 1) text = text // ', '
       text = text // int_to_str(vec(i))
    end do

    text = text // ']'
  end function format_int_vector

  pure function format_subscript(idx) result(text)
    !! Format an integer subscript tuple as '(i1, i2, ...)'.

    integer, intent(in) :: idx(:)

    character(:), allocatable :: text
    integer :: i

    text = '('

    do i = 1, size(idx)
       if(i > 1) text = text // ', '
       text = text // int_to_str(idx(i))
    end do

    text = text // ')'
  end function format_subscript

  subroutine print_test_result(name, passed, use_color, unit, detail)
    !! Print a single assertion outcome line and optional failure diagnostics.

    character(*), intent(in) :: name
    logical, intent(in) :: passed
    logical, intent(in) :: use_color
    integer, intent(in) :: unit
    character(*), intent(in) :: detail

    character(:), allocatable :: message_head, message_tail

    if(use_color) then
       message_head = name // ' => ' // achar(27)
       message_tail = achar(27) // '[0m'

       if(passed) then
          write(unit, '(A)') ' ' // message_head // '[32m PASSED! :)' // message_tail
       else
          write(unit, '(A)') ' ' // message_head // '[31m FAILED! :(' // message_tail
       end if
    else
       if(passed) then
          write(unit, '(A)') ' ' // name // ' => PASSED! :)'
       else
          write(unit, '(A)') ' ' // name // ' => FAILED! :('
       end if
    end if

    if((.not. passed) .and. len(detail) > 0) then
       write(unit, '(A)') '   detail: ' // detail
    end if
  end subroutine print_test_result

  subroutine report(self, unit)
    !! Print a summary report for this test suite.
    !! self Testify object.
    !! unit Optional output unit override.

    class(testify), intent(in) :: self
    integer, intent(in), optional :: unit

    integer :: out_unit
    character(:), allocatable :: status_text

    out_unit = self%output_unit
    if(present(unit)) out_unit = unit

    if(self%status) then
       if(self%use_color) then
          status_text = achar(27) // '[32mPASSED' // achar(27) // '[0m'
       else
          status_text = 'PASSED'
       end if
    else
       if(self%use_color) then
          status_text = achar(27) // '[31mFAILED' // achar(27) // '[0m'
       else
          status_text = 'FAILED'
       end if
    end if

    write(out_unit, '(A)') '------>'
    write(out_unit, '(A, A)') ' Test suite:              ', self%get_name()
    write(out_unit, '(A, A)') ' Overall status:          ', status_text
    write(out_unit, '(A, I0)') ' Total number of tests:   ', self%test_count
    write(out_unit, '(A, I0)') ' Number of tests passed:  ', self%pass_count
    write(out_unit, '(A, I0)') ' Number of tests failed:  ', self%get_fail_count()
    write(out_unit, '(A)') '<------'
    write(out_unit, '(A)')
  end subroutine report

  subroutine stop_on_failure(self, unit)
    !! Print the test report and exit with non-zero status if any assertion failed.
    !! self Testify object.
    !! unit Optional output unit override.

    class(testify), intent(in) :: self
    integer, intent(in), optional :: unit

    call self%report(unit = unit)

    if(.not. self%status) error stop 1
  end subroutine stop_on_failure
end module testify_m
