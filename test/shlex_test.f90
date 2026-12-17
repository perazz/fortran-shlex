! *************************************************************************************************
!                                   _____ __  ____    _______  __
!                                  / ___// / / / /   / ____/ |/ /
!                                  \__ \/ /_/ / /   / __/  |   /
!                                 ___/ / __  / /___/ /___ /   |
!                                /____/_/ /_/_____/_____//_/|_|
!
! MIT License
!
! (C) Federico Perini, 2023
!     A Fortran port of the Python standard library shlex module.
!
!     https://github.com/perazz/fortran-shlex
!
! *************************************************************************************************
program shlex_tests
    use shlex_module
    use iso_fortran_env, only: output_unit
    implicit none
    
    integer :: ms

    integer :: nfailed = 0
    integer :: npassed = 0

    ! Number of strings in get_sh_roundtrip_input
    integer, parameter :: N_SH_ROUNDTRIP = 306

    call add_test(test_1())
    call add_test(test_2())
    call add_test(test_3())
    call add_test(test_4())
    call add_test(test_5())
    call add_test(test_joined_1())
    call add_test(test_joined_2())
    call add_test(test_joined_3())
    call add_test(test_joined_4())
    call add_test(test_quotes_1())
    call add_test(test_sh_quote_python())
    call add_test(test_sh_quote_adversarial())
    call add_test(test_sh_quote_join())
    call add_test(test_ms_quote_force())
    call add_test(test_shell_quote_pointer())

    do ms=1,N_SH_ROUNDTRIP
        call add_test(test_sh_quote_lexer(ms))
        call add_test(test_sh_quote_shell(ms))
        if (nfailed>0) stop 1
    end do

    do ms=1,224
        call add_test(test_mslex(ms,ucrt=.false.))
        if (nfailed>0) stop 1
    end do
    
    do ms=1,110
        call add_test(test_mslex(ms,ucrt=.true.))
        if (nfailed>0) stop 1
    end do
    
    do ms=1,12
        call add_test(test_mslex_pretty(ms,cmd=.true.))
        if (nfailed>0) stop 1
    end do
    
    do ms=1,7
        call add_test(test_mslex_pretty(ms,cmd=.false.))
        if (nfailed>0) stop 1
    end do

    if (nfailed<=0) then
        print "(*(a,:,i0))", 'SUCCESS! all ',npassed,' tests passed.'
        stop 0
    else
        print "(*(a,:,i0))", 'ERROR: ',nfailed,' tests failed, ',npassed,' passed.'
        stop 1
    end if

    contains

    subroutine add_test(successful_test)
        logical, intent(in) :: successful_test
        if (successful_test) then
            npassed = npassed+1
        else
            nfailed = nfailed+1
        end if
    end subroutine add_test

    !
    logical function test_1() result(success)

       character(*), parameter :: string     = '~/a && b-c --color=auto || d *.py?'
       character(*), parameter :: results(7) = [character(12) :: '~/a', '&&', 'b-c', '--color=auto', '||', 'd', '*.py?']

       integer :: i
       type(shlex_token), allocatable :: tokens(:)

       tokens = shlex(string,success); if (.not.success) return
       success = size(tokens)==size(results); if (.not.success) return
       do i=1,size(tokens)
          success = tokens(i)%string==trim(results(i))
          if (.not.success) return
       end do
    end function test_1

    logical function test_2() result(success)

       character(*), parameter :: string     = &
       'one two "three four" "five \"six\"" seven#eight # nine # ten'//new_line('a')//' eleven ''twelve\\'' thirteen=13 fourteen/14'
       character(*), parameter :: results(*) = [character(13) :: 'one','two','three four','five "six"','seven#eight', &
                                                ' nine # ten','eleven','twelve\\','thirteen=13','fourteen/14']

       integer :: i
       type(shlex_token), allocatable :: tokens(:)

       tokens = shlex(string,success)
       if (.not.success) return
       success = size(tokens)==size(results)
       do i=1,size(tokens)
          success = tokens(i)%string==trim(results(i))
          if (.not.success) return
       end do
    end function test_2

    logical function test_3() result(success)

       character(*), parameter :: string     = &
       'one two "three four" "five \"six\"" seven#eight # nine # ten'//new_line('a')//' eleven ''twelve\\'' thirteen=13 fourteen/14'
       character(*), parameter :: results(*) = [character(13) :: 'one','two','three four','five "six"','seven#eight', &
                                                ' nine # ten','eleven','twelve\\','thirteen=13','fourteen/14']

       integer :: i
       character(len=:), allocatable :: tokens(:)

       tokens = split(string,success)
       if (.not.success) return
       success = size(tokens)==size(results)
       do i=1,size(tokens)
          success = tokens(i)==trim(results(i))
          if (.not.success) return
       end do
    end function test_3

    logical function test_4() result(success)

       character(*), parameter :: string     = &
       'gfortran.exe -Impif90/include -Lmpif90/lib '
       character(*), parameter :: results(*) = &
       [character(17) :: 'gfortran.exe', '-Impif90/include', '-Lmpif90/lib', '-l:libmsmpi.dll.a']

       integer :: i
       character(len=:), allocatable :: tokens(:)

       tokens = split(string,success)
       if (.not.success) return
       success = size(tokens)==size(results)
       do i=1,size(tokens)
          success = tokens(i)==trim(results(i))
          if (.not.success) return
       end do
    end function test_4

    logical function test_5() result(success)

       character(*), parameter :: string     = &
       'gfortran -I/opt/homebrew/Cellar/open-mpi/4.1.5/include -Wl,-flat_namespace -Wl,-commons,use_dylibs '&
       //'-I/opt/homebrew/Cellar/open-mpi/4.1.5/lib -L/opt/homebrew/Cellar/open-mpi/4.1.5/lib -L/opt/homebrew'&
       //'/opt/libevent/lib -lmpi_usempif08 -lmpi_usempi_ignore_tkr -lmpi_mpifh -lmpi'
       character(*), parameter :: results(*) = &
       [character(45) :: 'gfortran', '-I/opt/homebrew/Cellar/open-mpi/4.1.5/include', &
                         '-Wl,-flat_namespace', '-Wl,-commons,use_dylibs', &
                         '-I/opt/homebrew/Cellar/open-mpi/4.1.5/lib', &
                         '-L/opt/homebrew/Cellar/open-mpi/4.1.5/lib', &
                         '-L/opt/homebrew/opt/libevent/lib', &
                         '-lmpi_usempif08', '-lmpi_usempi_ignore_tkr','-lmpi_mpifh','-lmpi']

       integer :: i
       character(len=:), allocatable :: tokens(:)

       tokens = split(string,success)
       if (.not.success) return
       success = size(tokens)==size(results)
       do i=1,size(tokens)
          success = tokens(i)==trim(results(i))
          if (.not.success) return
       end do
    end function test_5

    ! fpm case input
    logical function test_joined_1() result(success)

        character(*), parameter :: string = &
        '-I/path/to/include -I /test -I"/path/to/include with spaces" -I "spaces here too" -L/path/to/lib -lmylib -O2 -g -Wall'

        character(*), parameter :: results(*) = [character(40) :: &
            '-I/path/to/include', '-I/test', '-I/path/to/include with spaces', '-Ispaces here too', &
            '-L/path/to/lib', '-lmylib', '-O2', '-g', '-Wall']

        integer :: i
        character(len=:), allocatable :: tokens(:)

        tokens = split(string, join_spaced=.true., success=success)
        if (.not.success) return
        success = size(tokens) == size(results)

        do i = 1, size(tokens)
            success = tokens(i) == trim(results(i))
            if (.not.success) return
        end do

    end function test_joined_1

    ! mixed spacing, no quoted flags
    logical function test_joined_2() result(success)

        character(*), parameter :: string = '-I include -L lib -O3 -Wall -lm'
        character(*), parameter :: results(*) = [character(10) :: '-Iinclude', '-Llib', '-O3', '-Wall', '-lm']

        integer :: i
        character(len=:), allocatable :: tokens(:)

        tokens = split(string, join_spaced=.true., success=success)
        if (.not.success) return
        success = size(tokens) == size(results)

        do i = 1, size(tokens)
            success = tokens(i) == trim(results(i))
            if (.not.success) return
        end do

    end function test_joined_2

    ! ensure flags with attached args are left untouched
    logical function test_joined_3() result(success)

        character(*), parameter :: string = '-I/path -I /spaced -DMACRO=1 -lfoo'
        character(*), parameter :: results(*) = [character(20) :: '-I/path', '-I/spaced', '-DMACRO=1', '-lfoo']

        integer :: i
        character(len=:), allocatable :: tokens(:)

        tokens = split(string, join_spaced=.true., success=success)
        if (.not.success) return
        success = size(tokens) == size(results)

        do i = 1, size(tokens)
            success = tokens(i) == trim(results(i))
            if (.not.success) return
        end do

    end function test_joined_3

    ! test from fpm netCDF metapackage
    logical function test_joined_4() result(success)

        character(*), parameter :: string = &
        '-I/path/to/include -I /test -I"/path/to/include with spaces" -I "spaces here too" -L/path/to/lib -lmylib'
        character(*), parameter :: results(*) = [character(64) :: '-I/path/to/include','-I/test',&
        '-I"/path/to/include with spaces"','-I"spaces here too"','-L/path/to/lib','-lmylib']

        integer :: i
        character(len=:), allocatable :: tokens(:)

        tokens = split(string, join_spaced=.true., keep_quotes=.true., success=success)
        if (.not.success) return
        success = size(tokens) == size(results)

        do i = 1, size(tokens)
            success = tokens(i) == trim(results(i))
            if (.not.success) return
        end do

    end function test_joined_4

    ! test from fpm netCDF metapackage
    logical function test_quotes_1() result(success)

        character(*), parameter :: string = &
        '-I/path/to/include -I /test -I"/path/to/include with spaces" -I "spaces here too" -L/path/to/lib -lmylib'
        character(*), parameter :: results(*) = [character(64) :: '-I/path/to/include','-I','/test',&
        '-I"/path/to/include with spaces"','-I','"spaces here too"','-L/path/to/lib','-lmylib']

        integer :: i
        character(len=:), allocatable :: tokens(:)

        tokens = split(string, join_spaced=.false., keep_quotes=.true., success=success)
        if (.not.success) return
        success = size(tokens) == size(results)

        do i = 1, size(tokens)
            success = tokens(i) == trim(results(i))
            if (.not.success) return
        end do

    end function test_quotes_1

    ! Same length and same characters: unlike ==, trailing spaces count
    pure logical function same_string(a,b)
        character(*), intent(in) :: a,b
        same_string = len(a)==len(b)
        if (same_string) same_string = a==b
    end function same_string

    ! sh_quote(input[,force]) gives exactly the expected string
    logical function sh_quote_is(input,expected,force) result(success)
        character(*), intent(in) :: input,expected
        logical, optional, intent(in) :: force

        character(:), allocatable :: quoted

        if (present(force)) then
            quoted = sh_quote(input,force=force)
        else
            quoted = sh_quote(input)
        end if
        success = same_string(quoted,expected)
        if (.not.success) print "(*(a))", 'sh_quote(',input,') gives [',quoted,'], expected [',expected,']'
    end function sh_quote_is

    ! Python's sh_quote tests (CPython Lib/test/test_shlex.py: testQuote, testForceQuote)
    logical function test_sh_quote_python() result(success)

        character(*), parameter :: safe = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789@%_-+=:,./'
        ! Unsafe characters: "`$\! and three UTF-8 letters (e acute, a grave, sharp s)
        character(2), parameter :: unsafe(*) = [character(2) :: '"', '`', '$', '\', '!', &
                                                achar(195)//achar(169), achar(195)//achar(160), achar(195)//achar(159)]
        integer :: i
        character(:), allocatable :: u

        success = .true.
        if (.not.sh_quote_is('', "''")) success = .false.
        if (.not.sh_quote_is(safe, safe)) success = .false.
        if (.not.sh_quote_is('test file name', "'test file name'")) success = .false.
        do i=1,size(unsafe)
            u = trim(unsafe(i))
            if (.not.sh_quote_is('test'//u//'name', "'test"//u//"name'")) success = .false.
            if (.not.sh_quote_is("test"//u//"'name'", "'test"//u//"'""'""'name'""'""''")) success = .false.
        end do

        if (.not.sh_quote_is('spam', 'spam')) success = .false.
        if (.not.sh_quote_is('spam', 'spam', force=.false.)) success = .false.
        if (.not.sh_quote_is('spam', "'spam'", force=.true.)) success = .false.
        if (.not.sh_quote_is('spam eggs', "'spam eggs'", force=.false.)) success = .false.
        if (.not.sh_quote_is('spam eggs', "'spam eggs'", force=.true.)) success = .false.
        if (.not.sh_quote_is("two's-complement", "'two'""'""'s-complement'", force=.false.)) success = .false.
        if (.not.sh_quote_is('', "''", force=.true.)) success = .false.

        ! for_cmd has no effect on a POSIX shell
        if (.not.same_string(sh_quote('spam eggs',for_cmd=.true.), "'spam eggs'")) success = .false.
        if (.not.same_string(sh_quote('spam eggs',for_cmd=.false.), "'spam eggs'")) success = .false.
        if (.not.same_string(sh_quote('spam',.true.,.true.), "'spam'")) success = .false.

    end function test_sh_quote_python

    ! Tests of Go's shellescape.Quote, which is the same algorithm (github.com/alessio/shellescape)
    logical function test_sh_quote_adversarial() result(success)

        success = .true.
        if (.not.sh_quote_is('"double quoted"', "'""double quoted""'")) success = .false.
        if (.not.sh_quote_is("'single quoted'", "''""'""'single quoted'""'""''")) success = .false.
        if (.not.sh_quote_is('no quotes', "'no quotes'")) success = .false.
        if (.not.sh_quote_is(';', "';'")) success = .false.
        if (.not.sh_quote_is('`echo hello`', "'`echo hello`'")) success = .false.
        if (.not.sh_quote_is(';${}', "';${}'")) success = .false.
        if (.not.sh_quote_is('foo.example.com', 'foo.example.com')) success = .false.
        if (.not.sh_quote_is('; rm -rf / ;', "'; rm -rf / ;'")) success = .false.
        if (.not.sh_quote_is('foo && bar', "'foo && bar'")) success = .false.
        if (.not.sh_quote_is('foo || bar', "'foo || bar'")) success = .false.
        if (.not.sh_quote_is('cat /etc/passwd | mail bad@actor.com', "'cat /etc/passwd | mail bad@actor.com'")) &
            success = .false.
        if (.not.sh_quote_is('$(reboot)', "'$(reboot)'")) success = .false.
        if (.not.sh_quote_is('`id`', "'`id`'")) success = .false.
        if (.not.sh_quote_is('`echo $(whoami)`', "'`echo $(whoami)`'")) success = .false.
        if (.not.sh_quote_is('$PATH', "'$PATH'")) success = .false.
        if (.not.sh_quote_is('${HOME}', "'${HOME}'")) success = .false.
        if (.not.sh_quote_is("'", "''""'""''")) success = .false.
        if (.not.sh_quote_is("'''", "''""'""''""'""''""'""''")) success = .false.
        if (.not.sh_quote_is("don't say 'never'", "'don'""'""'t say '""'""'never'""'""''")) success = .false.
        if (.not.sh_quote_is('"quoted"', "'""quoted""'")) success = .false.
        if (.not.sh_quote_is("'\""'", "''""'""'\""'""'""''")) success = .false.
        if (.not.sh_quote_is('foo'//NEWLINE//'bar'//TAB//'baz', "'foo"//NEWLINE//"bar"//TAB//"baz'")) success = .false.
        if (.not.sh_quote_is('* ? [a-z] {1..10}', "'* ? [a-z] {1..10}'")) success = .false.
        if (.not.sh_quote_is('> /dev/null 2>&1', "'> /dev/null 2>&1'")) success = .false.
        if (.not.sh_quote_is('<(ls -la)', "'<(ls -la)'")) success = .false.
        if (.not.sh_quote_is('C:\Program Files\App\', "'C:\Program Files\App\'")) success = .false.

        ! Shell metacharacters the safe set leaves out
        if (.not.sh_quote_is('~root', "'~root'")) success = .false.
        if (.not.sh_quote_is('a#b', "'a#b'")) success = .false.
        if (.not.sh_quote_is('a^b', "'a^b'")) success = .false.
        if (.not.sh_quote_is('a!b', "'a!b'")) success = .false.
        if (.not.sh_quote_is('a*b', "'a*b'")) success = .false.

    end function test_sh_quote_adversarial

    ! Joined quoted words (as Python's shlex.join), and their split back
    logical function test_sh_quote_join() result(success)

        integer :: i
        logical :: ok
        character(:), allocatable :: joined
        type(shlex_token), allocatable :: tokens(:)

        success = .true.

        ! CPython testJoin
        if (.not.same_string(sh_quote('a ')//' '//sh_quote('b'), "'a ' b")) success = .false.
        if (.not.same_string(sh_quote('a')//' '//sh_quote(' b'), "a ' b'")) success = .false.
        if (.not.same_string(sh_quote('a')//' '//sh_quote(' ')//' '//sh_quote('b'), "a ' ' b")) success = .false.
        if (.not.same_string(sh_quote('"a')//' '//sh_quote('b"'), "'""a' 'b""'")) success = .false.

        ! Rust shell-words test_join, Go shellescape QuoteCommand
        if (.not.same_string(sh_quote('a')//' '//sh_quote('b')//' '//sh_quote('c'), 'a b c')) success = .false.
        if (.not.same_string(sh_quote(' ')//' '//sh_quote('$')//' '//sh_quote(NEWLINE), "' ' '$' '"//NEWLINE//"'")) &
            success = .false.
        if (.not.same_string(sh_quote('ls')//' '//sh_quote('-l')//' '//sh_quote('file with space'), &
                             "ls -l 'file with space'")) success = .false.
        if (.not.success) then
            print *, 'sh_quote: joined words differ'
            return
        end if

        ! Join every round-trip string and split them back
        joined = sh_quote(get_sh_roundtrip_input(1))
        do i=2,N_SH_ROUNDTRIP
            joined = joined//' '//sh_quote(get_sh_roundtrip_input(i))
        end do
        tokens = shlex(joined,ok)
        success = ok
        if (success) success = size(tokens)==N_SH_ROUNDTRIP
        if (.not.success) then
            print *, 'sh_quote: joined words do not split back into ',N_SH_ROUNDTRIP,' words'
            return
        end if
        do i=1,N_SH_ROUNDTRIP
            if (.not.same_string(tokens(i)%string,get_sh_roundtrip_input(i))) then
                print "(a,i0,*(a))", 'sh_quote: joined word ',i,' splits back as [',tokens(i)%string,']'
                success = .false.
            end if
        end do

    end function test_sh_quote_join

    ! ms_quote(force=.true.) quotes a string that needs no quoting, and changes nothing else
    logical function test_ms_quote_force() result(success)

        integer :: id
        logical :: cmd
        type(shlex_token) :: error
        character(:), allocatable :: pattern,results,forced,tokens(:)

        success = .true.
        if (.not.same_string(ms_quote('foo',force=.true.), '"foo"')) success = .false.
        if (.not.same_string(ms_quote('foo',for_cmd=.false.,force=.true.), '"foo"')) success = .false.
        if (.not.same_string(ms_quote('foo',force=.false.), 'foo')) success = .false.
        if (.not.same_string(ms_quote('foo\',force=.true.), '"foo\\"')) success = .false.
        if (.not.same_string(ms_quote('foo\',for_cmd=.false.,force=.true.), '"foo\\"')) success = .false.
        if (.not.same_string(ms_quote('',force=.true.), '""')) success = .false.
        if (.not.same_string(ms_quote('foo bar',force=.true.), '"foo bar"')) success = .false.
        if (.not.same_string(ms_quote('a&b',force=.true.), ms_quote('a&b'))) success = .false.
        if (.not.success) then
            print *, 'ms_quote: wrong result with force'
            return
        end if

        ! Every quote example, forced, still splits back into the original
        do id=1,19
            cmd = id<=12
            if (cmd) then
                call get_mslex_pretty_example(id,pattern,results)
            else
                call get_mslex_not_cmd_example(id-12,pattern,results)
            end if
            forced = ms_quote(pattern,for_cmd=cmd,force=.true.)
            tokens = ms_split(forced,like_cmd=cmd,error=error)
            success = error%type==0
            if (success) success = size(tokens)==1
            if (success) success = same_string(trim(tokens(1)),pattern)
            if (.not.success) then
                print "(*(a))", 'ms_quote(',pattern,',force=.true.) gives [',forced,'], which does not split back'
                return
            end if
        end do

    end function test_ms_quote_force

    ! sh_quote and ms_quote share the shell_quote interface: a procedure pointer can pick either
    logical function test_shell_quote_pointer() result(success)

        procedure(shell_quote), pointer :: quote

        quote => sh_quote
        success = same_string(quote('my build'), "'my build'")
        if (success) success = same_string(quote('build',force=.true.), "'build'")
        if (success) success = same_string(quote("it's",for_cmd=.true.), "'it'""'""'s'")

        quote => ms_quote
        if (success) success = same_string(quote('my build'), '"my build"')
        if (success) success = same_string(quote('build',force=.true.), '"build"')
        if (success) success = same_string(quote('100%',for_cmd=.true.), '100^%')

        if (.not.success) print *, 'shell_quote: a procedure pointer to sh_quote or ms_quote gives a wrong result'

    end function test_shell_quote_pointer

    ! The quoted string splits back into the original, as one word
    logical function test_sh_quote_lexer(id) result(success)
        integer, intent(in) :: id

        character(:), allocatable :: input,quoted
        type(shlex_token), allocatable :: tokens(:)

        input  = get_sh_roundtrip_input(id)
        quoted = sh_quote(input)
        tokens = shlex(quoted,success)
        if (success) success = size(tokens)==1
        if (success) success = same_string(tokens(1)%string,input)
        if (.not.success) print "(a,i0,*(a))", 'sh_quote round trip ',id,': [',input,'] quoted as [',quoted,'] does not split back'

    end function test_sh_quote_lexer

    ! A POSIX shell reads the quoted string back as the original (skipped without /bin/sh)
    logical function test_sh_quote_shell(id) result(success)
        integer, intent(in) :: id

        character(*), parameter :: output_file = 'shlex_sh_quote_test.tmp'
        character(:), allocatable :: input,output
        logical :: has_shell
        integer :: stat,cmdstat,unit,length

        inquire(file='/bin/sh',exist=has_shell)
        success = .true.
        if (.not.has_shell) return

        ! execute_command_line runs the command with /bin/sh -c
        input = get_sh_roundtrip_input(id)
        call execute_command_line("printf '%s' "//sh_quote(input)//' > '//output_file, &
                                  exitstat=stat,cmdstat=cmdstat)
        success = stat==0 .and. cmdstat==0
        if (success) then
            open(newunit=unit,file=output_file,access='stream',form='unformatted',status='old',iostat=stat)
            success = stat==0
        end if
        if (success) then
            inquire(unit=unit,size=length)
            allocate(character(len=length) :: output)
            if (length>0) read(unit,iostat=stat) output
            close(unit,status='delete')
            success = stat==0 .and. same_string(output,input)
        end if
        if (.not.success) print "(a,i0,*(a))", 'sh_quote shell round trip ',id,': [',input,'] quoted as [', &
                                               sh_quote(input),'] does not come back from /bin/sh'

    end function test_sh_quote_shell

    ! Strings to quote, from the quote and join tests of other shell quoting libraries
    function get_sh_roundtrip_input(id) result(input)
        integer, intent(in) :: id
        character(:), allocatable :: input

        select case (id)
          ! CPython Lib/test/test_shlex.py: testQuote, testForceQuote, testJoin, and the split results
          ! of its data and posix_data tables (testJoinRoundtrip)
          case (1); input = 'a '
          case (2); input = ' b'
          case (3); input = ' '
          case (4); input = '"a'
          case (5); input = 'b"'
          case (6); input = 'two''s-complement'
          case (7); input = 'test file name'
          case (8); input = 'spam eggs'
          case (9); input = 'test"name'
          case (10); input = 'test`name'
          case (11); input = 'test$name'
          case (12); input = 'test\name'
          case (13); input = 'test!name'
          case (14); input = 'test'//achar(195)//achar(169)//'name'
          case (15); input = 'test'//achar(195)//achar(160)//'name'
          case (16); input = 'test'//achar(195)//achar(159)//'name'
          case (17); input = 'test"''name'''
          case (18); input = 'test`''name'''
          case (19); input = 'test$''name'''
          case (20); input = 'test\''name'''
          case (21); input = 'test!''name'''
          case (22); input = 'test'//achar(195)//achar(169)//'''name'''
          case (23); input = 'test'//achar(195)//achar(160)//'''name'''
          case (24); input = 'test'//achar(195)//achar(159)//'''name'''
          case (25); input = 'x'
          case (26); input = 'foo'
          case (27); input = 'bar'
          case (28); input = 'bla'
          case (29); input = 'fasel'
          case (30); input = 'y'
          case (31); input = 'z'
          case (32); input = 'xxxx'
          case (33); input = '\'
          case (34); input = '"bar"'
          case (35); input = '"foo"'
          case (36); input = '"bla"'
          case (37); input = '''bar'''
          case (38); input = '''foo'''
          case (39); input = '''bla'''
          case (40); input = 'blurb'
          case (41); input = 'foo"bar"bar"fasel"'
          case (42); input = 'baz'
          case (43); input = 'foo''bar''bar''fasel'''
          case (44); input = '""'
          case (45); input = ''''''
          case (46); input = '"\"'
          case (47); input = '"foo\ bar"'
          case (48); input = '"foo\\ bar"'
          case (49); input = '"foo\\ bar\"'
          case (50); input = '"foo\\"'
          case (51); input = 'dfadf"'
          case (52); input = '"foo\\\ bar\"'
          case (53); input = '"foo\\\x bar\"'
          case (54); input = '"foo\x bar\"'
          case (55); input = '''foo\ bar'''
          case (56); input = '''foo\\ bar'''
          case (57); input = 'df''a'
          case (58); input = '''df'''
          case (59); input = '"foo\x"'
          case (60); input = '"foo\ "'
          case (61); input = 'xx'
          case (62); input = '"foo\ x\x"'
          case (63); input = '"foo\ x\x\\"'
          case (64); input = '"foobar"'
          case (65); input = '''"fo'''
          case (66); input = 'obar"'
          case (67); input = '''don'''
          case (68); input = 't'''
          case (69); input = 'foobaz'
          case (70); input = ':'
          case (71); input = '-'
          case (72); input = ')'
          case (73); input = ';'
          case (74); input = achar(195)//achar(161)
          case (75); input = achar(195)//achar(169)
          case (76); input = achar(195)//achar(173)
          case (77); input = achar(195)//achar(179)
          case (78); input = achar(195)//achar(186)
          case (79); input = ' x'
          case (80); input = ' bar'
          case (81); input = 'foobarbarfasel'
          case (82); input = ''
          case (83); input = '"'
          case (84); input = 'foo\ bar'
          case (85); input = 'foo\ bar"'
          case (86); input = 'foo\'
          case (87); input = 'bar"'
          case (88); input = 'foo\ bar" dfadf'
          case (89); input = 'foo\\ bar" dfadf'
          case (90); input = 'foo\\x bar" dfadf'
          case (91); input = 'foo\x bar" dfadf'
          case (92); input = ''''
          case (93); input = 'foo\\ bar'
          case (94); input = 'foo\\x bar" df''a\ ''df'
          case (95); input = '"foo'
          case (96); input = '"foox'
          case (97); input = 'foo\x'
          case (98); input = 'foo\ '
          case (99); input = 'foo xx'
          case (100); input = 'foo xx"'
          case (101); input = 'foo\ x\x'
          case (102); input = 'foo\ x\x\'
          case (103); input = 'foo\ x\x\foobar'
          case (104); input = 'foo\ x\x\''foobar'
          case (105); input = 'foo\ x\x\''fo''obar'
          case (106); input = 'don''t'
          case (107); input = 'foo bar'
          case (108); input = ':-)'
          case (109); input = ';-)'
          case (110); input = achar(195)//achar(161)//achar(195)//achar(169)//achar(195)//achar(173)//achar(195) &
                                & //achar(179)//achar(195)//achar(186)
          ! Rust shell-words (github.com/tmiasko/shell-words): test_quote, test_join, join_followed_by_split_is_identity
          case (111); input = 'abc'
          case (112); input = 'a '//NEWLINE//'  b'
          case (113); input = 'X'''//NEWLINE//'Y'
          case (114); input = '~root'
          case (115); input = '$'
          case (116); input = NEWLINE
          case (117); input = 'a'
          case (118); input = 'b'
          case (119); input = 'c'
          case (120); input = 'python'
          case (121); input = '-c'
          case (122); input = 'print(''Hello world!'')'
          case (123); input = 'echo'
          case (124); input = ' arg with spaces '
          case (125); input = 'arg '' with " quotes'
          case (126); input = 'even newlines are quoted correctly'//NEWLINE
          case (127); input = NEWLINE//NEWLINE//TAB//' '
          case (128); input = '`test`'
          case (129); input = 'cat'
          case (130); input = '~user/log*'
          case (131); input = 'test'
          case (132); input = '''a "b'
          case (133); input = '"X'''
          case (134); input = 'empty'
          ! Rust shlex (github.com/comex/rust-shlex): test_quote
          case (135); input = 'foobar'
          case (136); input = '"foo bar''"'
          case (137); input = '''foo bar'''
          case (138); input = '"'''
          case (139); input = 'hello!world'
          case (140); input = '''hello!world'
          case (141); input = '''hello!'
          case (142); input = 'hello ^ world'
          case (143); input = 'hello^'
          case (144); input = '!world'''
          case (145); input = '{a, b}'
          case (146); input = '^'
          case (147); input = 'foo^bar'
          case (148); input = NEWLINE//'x^'
          case (149); input = NEWLINE//'^x'
          case (150); input = NEWLINE//' ^x'
          case (151); input = '{a,b}'
          case (152); input = 'a,b'
          case (153); input = 'a..b'
          case (154); input = '''$'
          case (155); input = '"^'
          ! Go go-shellquote (github.com/kballard/go-shellquote): TestSimpleJoin
          case (156); input = 'hello goodbye'
          case (157); input = 'hello'
          case (158); input = 'goodbye'
          case (159); input = 'don''t you know the dewey decimal system?'
          case (160); input = 'you'
          case (161); input = 'know'
          case (162); input = 'the'
          case (163); input = 'dewey'
          case (164); input = 'decimal'
          case (165); input = 'system?'
          case (166); input = '~user'
          case (167); input = 'u~ser'
          case (168); input = ' ~user'
          case (169); input = '!~user'
          case (170); input = 'foo*'
          case (171); input = 'M{ovies,usic}'
          case (172); input = 'ab[cd]'
          case (173); input = '%3'
          case (174); input = 'one'
          case (175); input = 'three'
          case (176); input = 'some(parentheses)'
          case (177); input = '$some_ot~her_)spe!cial_*_characters'
          case (178); input = ''' '
          ! JavaScript shell-quote (github.com/ljharb/shell-quote): test/quote.js, with its operators,
          ! globs and comments as plain words
          case (179); input = 'c d'
          case (180); input = 'it''s a "neat thing"'
          case (181); input = '`'
          case (182); input = 'a'//NEWLINE//'b'
          case (183); input = ' #(){}*|][!'
          case (184); input = '''#(){}*|][!'
          case (185); input = 'X#(){}*|][!'
          case (186); input = 'a'//NEWLINE//'#'//NEWLINE//'b'
          case (187); input = '><;{}'
          case (188); input = 'a\x'
          case (189); input = 'a"b'
          case (190); input = '"a"b"'
          case (191); input = 'a\"b'
          case (192); input = 'a\b'
          case (193); input = '~'
          case (194); input = '~/foo'
          case (195); input = '~+'
          case (196); input = '~-'
          case (197); input = 'a~b'
          case (198); input = 'x~'
          case (199); input = 'foo \ bar'
          case (200); input = 'foo \\ bar'
          case (201); input = 'foo\'//NEWLINE//'bar'
          case (202); input = 'make'
          case (203); input = 'CFLAGS=-DRELEASE'
          case (204); input = 'a@b'
          case (205); input = 'a^b'
          case (206); input = 'a:b'
          case (207); input = 'a!b'
          case (208); input = 'O''Brien!'
          case (209); input = 'plain'
          case (210); input = '''!'
          case (211); input = 'a\''!b'
          case (212); input = 'O''Brien! "$HOME" `printf unexpected`;'//NEWLINE//'[*]'
          case (213); input = '`:\a\b'
          case (214); input = '-x'
          case (215); input = '||'
          case (216); input = '&&'
          case (217); input = ';;'
          case (218); input = '|&'
          case (219); input = '<('
          case (220); input = '<<<'
          case (221); input = '>>'
          case (222); input = '>&'
          case (223); input = '<&'
          case (224); input = '&'
          case (225); input = '('
          case (226); input = '|'
          case (227); input = '<'
          case (228); input = '>'
          case (229); input = '<<'
          case (230); input = '<<-'
          case (231); input = '<>'
          case (232); input = '>|'
          case (233); input = '>('
          case (234); input = '&>'
          case (235); input = '&>>'
          case (236); input = ';&'
          case (237); input = ';;&'
          case (238); input = ';'//NEWLINE//'id'
          case (239); input = ';'//CARRIAGE//'id'
          case (240); input = ';'//achar(226)//achar(128)//achar(168)//'id'
          case (241); input = ';'//achar(226)//achar(128)//achar(169)//'id'
          case (242); input = 'test/*.test.js'
          case (243); input = '?ab'
          case (244); input = '[ab]c'
          case (245); input = 'my dir/*.txt'
          case (246); input = 'a$b'
          case (247); input = 'a'//achar(226)//achar(128)//achar(168)//'b'
          case (248); input = '~/*.txt'
          case (249); input = '~root/.bashr*'
          case (250); input = '~+/*'
          case (251); input = '~-/*'
          case (252); input = '~x*'
          case (253); input = 'a~b*'
          case (254); input = ' a comment'
          case (255); input = 'a'//CARRIAGE//'b'
          case (256); input = 'a'//NEWLINE//'id;#'
          case (257); input = 'it''s'//NEWLINE//'id;#'
          case (258); input = 'curl'
          case (259); input = 'http://x/#frag'
          ! Go shellescape (github.com/alessio/shellescape): Quote tests and examples
          case (260); input = '"double quoted"'
          case (261); input = '''single quoted'''
          case (262); input = 'no quotes'
          case (263); input = '`echo hello`'
          case (264); input = ';${}'
          case (265); input = 'foo.example.com'
          case (266); input = '; rm -rf / ;'
          case (267); input = 'foo && bar'
          case (268); input = 'foo || bar'
          case (269); input = 'cat /etc/passwd | mail bad@actor.com'
          case (270); input = '$(reboot)'
          case (271); input = '`id`'
          case (272); input = '`echo $(whoami)`'
          case (273); input = '$PATH'
          case (274); input = '${HOME}'
          case (275); input = ''''''''
          case (276); input = 'don''t say ''never'''
          case (277); input = '"quoted"'
          case (278); input = '''\"'''
          case (279); input = 'foo'//NEWLINE//'bar'//TAB//'baz'
          case (280); input = '* ? [a-z] {1..10}'
          case (281); input = '> /dev/null 2>&1'
          case (282); input = '<(ls -la)'
          case (283); input = 'C:\Program Files\App\'
          case (284); input = achar(227)//achar(129)//achar(147)//achar(227)//achar(130)//achar(147)//achar(227) &
                                & //achar(129)//achar(171)//achar(227)//achar(129)//achar(161)//achar(227) &
                                & //achar(129)//achar(175)//achar(228)//achar(184)//achar(150)//achar(231) &
                                & //achar(149)//achar(140)//' '//achar(240)//achar(159)//achar(154)//achar(128)
          case (285); input = 'ls'
          case (286); input = '-l'
          case (287); input = 'file with space'
          case (288); input = 'myfile; rm -rf /'
          case (289); input = 'filename with space'
          case (290); input = '-lh'
          ! Ruby shellwords (github.com/ruby/shellwords): test_shellescape, test_whitespace, test_multibyte_characters
          case (291); input = '^AZaz09_\-.,:/@'//NEWLINE//'+''"'
          case (292); input = '  '
          case (293); input = NEWLINE//NEWLINE
          case (294); input = TAB
          case (295); input = TAB//TAB
          case (296); input = ' '//NEWLINE//TAB
          case (297); input = achar(227)//achar(129)//achar(130)//achar(227)//achar(129)//achar(132)
          case (298); input = 'ps'
          case (299); input = '-p'
          ! Paths and arguments fpm passes to a shell (fortran-lang/fpm#1451)
          case (300); input = '/Users/John Smith/.local/share/fpm/dependencies'
          case (301); input = 'my build'
          case (302); input = '-n'
          case (303); input = '--'
          case (304); input = '%s'
          case (305); input = 'it''s'//TAB//'$HOME'//CARRIAGE
          case (306); input = 'caf'//achar(195)//achar(169)//' cr'//achar(195)//achar(168)//'me'
          case default
             error stop 'get_sh_roundtrip_input: no such string'
        end select
    end function get_sh_roundtrip_input


    ! Test case: empty string []
    logical function test_mslex(id,ucrt) result(success)        
        integer, intent(in) :: id
        logical, intent(in) :: ucrt
        
        integer :: i
        type(shlex_token) :: error        
        character(:), allocatable :: pattern,results(:),tokens(:)
        
        ! Get test 
        if (ucrt) then 
           call get_mslex_ucrt_test(id,pattern,results) 
        else
           call get_mslex_test(id,pattern,results)
        endif
        
        tokens = ms_split(pattern, like_cmd=.false., error=error, ucrt=ucrt)
        success = error%type==0
        if (.not.success) return

        success = size(tokens) == size(results)        
        do i = 1, size(tokens)
            success = success .and. trim(tokens(i)) == trim(results(i))
            if (.not.success) return
        end do
    end function test_mslex

    ! Test case: empty string []
    logical function test_mslex_pretty(id,cmd) result(success)        
        integer, intent(in) :: id
        logical, intent(in) :: cmd
        
        integer :: i
        type(shlex_token) :: error   
        character(:), allocatable :: pattern,results,tokens(:),expected(:)
        
        ! Get test 
        if (cmd) then 
           call get_mslex_pretty_example(id,pattern,results)
        else
           call get_mslex_not_cmd_example(id,pattern,results)
        endif
        
        success = ms_quote(pattern,for_cmd=cmd)==results
        if (.not.success) return
        
        tokens = ms_split(results, like_cmd=cmd, error=error)
        success = error%type==0 .and.  size(tokens)==1
        
        if (.not.success) return

        if (cmd) then 
            tokens   = ms_split(results // " " // results // " foo bar")        
            expected = [character(len=max(3,len(pattern))) :: pattern, pattern, "foo", "bar"]
        else
            tokens   = ms_split(results // " " // results, like_cmd=cmd)
            expected = [character(len=len(pattern)) :: pattern,pattern]
        endif
        
        success  = all(tokens==expected)
        
        if (.not.success) then 
            do i=1,size(tokens)
               print *, tokens(i),' | ',expected(i)
            end do
        end if
        
    end function test_mslex_pretty

    subroutine get_mslex_test(id,pattern,expected_result)
        integer, intent(in) :: id
        character(:), allocatable, intent(out) :: pattern, expected_result(:)
        
        select case (id)
          case (1)
             pattern = ''
             allocate(character(len=0) :: expected_result(0))

          case (2)
             pattern = '"'
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (3)
             pattern = '""'
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (4)
             pattern = '"""'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (5)
             pattern = '""""'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (6)
             pattern = '"""""'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (7)
             pattern = '""""""'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (8)
             pattern = '"""""""'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (9)
             pattern = '""""""""'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (10)
             pattern = '"""""""""'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '"""'

          case (11)
             pattern = '""""""""""'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '"""'

          case (12)
             pattern = ' "'
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (13)
             pattern = ' ""'
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (14)
             pattern = ' """'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (15)
             pattern = ' """"'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (16)
             pattern = ' """""'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (17)
             pattern = ' """"""'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (18)
             pattern = ' """""""'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (19)
             pattern = ' """"""""'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (20)
             pattern = ' """"""""""'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '"""'

          case (21)
             pattern = ' '
             allocate(character(len=0) :: expected_result(0))

          case (22)
             pattern = '" '
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = ' '

          case (23)
             pattern = '"" '
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (24)
            
             pattern = '""" '
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (25)
             pattern = '"""" '
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '" '

          case (26)
             pattern = '""""" '
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '"'

          case (27)
             pattern = '"""""" '
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (28)
             pattern = '""""""" '
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '"" '

          case (29)
             pattern = '"""""""" '
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '""'

          case (30)
             pattern = '""""""""" '
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '"""'

          case (31)
             pattern = '"""""""""" '
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '""" '

          case (32)
             pattern = 'x'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (33)
             pattern = 'x"'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (34)
             pattern = 'foo'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = 'foo'

          case (35)
             pattern = 'foo    "bar baz"'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'foo'
             expected_result(2) = 'bar baz'

          case (36)
             pattern = '"abc" d e'
             allocate(character(len=3) :: expected_result(3))
             expected_result(1) = 'abc'
             expected_result(2) = 'd'
             expected_result(3) = 'e'

          case (37)
             pattern = '"a\bc" d e'
             allocate(character(len=4) :: expected_result(3))
             expected_result(1) = 'a\bc'
             expected_result(2) = 'd'
             expected_result(3) = 'e'

          case (38)
             pattern = 'a\\\b d"e f"g h'
             allocate(character(len=5) :: expected_result(3))
             expected_result(1) = 'a\\\b'
             expected_result(2) = 'de fg'
             expected_result(3) = 'h'

          case (39)
             pattern = 'a\\\"b c d'
             allocate(character(len=4) :: expected_result(3))
             expected_result(1) = 'a\"b'
             expected_result(2) = 'c'
             expected_result(3) = 'd'

          case (40)
             pattern = 'a\\\\"b c" d e'
             allocate(character(len=6) :: expected_result(3))
             expected_result(1) = 'a\\b c'
             expected_result(2) = 'd'
             expected_result(3) = 'e'

          case (41)
             pattern = '"" "" ""'
             allocate(character(len=0) :: expected_result(3))
             expected_result(1) = ''
             expected_result(2) = ''
             expected_result(3) = ''

          case (42)
             pattern = ' x'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (43)
             pattern = '" x'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = ' x'

          case (44)
             pattern = '"" x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = ''
             expected_result(2) = 'x'

          case (45)
             pattern = '""" x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = '"'
             expected_result(2) = 'x'

          case (46)
             pattern = '"""" x'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '" x'

          case (47)
             pattern = '""""" x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = '"'
             expected_result(2) = 'x'

          case (48)
             pattern = '"""""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '""'
             expected_result(2) = 'x'

          case (49)
             pattern = '""""""" x'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '"" x'

          case (50)
             pattern = '"""""""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '""'
             expected_result(2) = 'x'

          case (51)
             pattern = '""""""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '"""'
             expected_result(2) = 'x'

          case (52)
             pattern = '"""""""""" x'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = '""" x'

          case (53)
             pattern = '""""""""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '"""'
             expected_result(2) = 'x'

          case (54)
             pattern = '"""""""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '""""'
             expected_result(2) = 'x'

          case (55)
             pattern = '""""""""""""" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = '"""" x'

          case (56)
             pattern = '"aaa x'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = 'aaa x'

          case (57)
             pattern = '"aaa" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = 'aaa'
             expected_result(2) = 'x'

          case (58)
             pattern = '"aaa"" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = 'aaa"'
             expected_result(2) = 'x'

          case (59)
             pattern = '"aaa""" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = 'aaa" x'

          case (60)
             pattern = '"aaa"""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = 'aaa"'
             expected_result(2) = 'x'

          case (61)
             pattern = '"aaa""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa""'
             expected_result(2) = 'x'

          case (62)
             pattern = '"aaa"""""" x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'aaa"" x'

          case (63)
             pattern = '"aaa""""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa""'
             expected_result(2) = 'x'

          case (64)
             pattern = '"aaa"""""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa"""'
             expected_result(2) = 'x'

          case (65)
             pattern = '"aaa""""""""" x'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'aaa""" x'

          case (66)
             pattern = '"aaa"""""""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa"""'
             expected_result(2) = 'x'

          case (67)
             pattern = '"aaa""""""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa""""'
             expected_result(2) = 'x'

          case (68)
             pattern = '"aaa"""""""""""" x'
             allocate(character(len=9) :: expected_result(1))
             expected_result(1) = 'aaa"""" x'

          case (69)
             pattern = '"aaa\ x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = 'aaa\ x'

          case (70)
             pattern = '"aaa\" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = 'aaa" x'

          case (71)
             pattern = '"aaa\"" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = 'aaa"'
             expected_result(2) = 'x'

          case (72)
             pattern = '"aaa\""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa""'
             expected_result(2) = 'x'

          case (73)
             pattern = '"aaa\"""" x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'aaa"" x'

          case (74)
             pattern = '"aaa\""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa""'
             expected_result(2) = 'x'

          case (75)
             pattern = '"aaa\"""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa"""'
             expected_result(2) = 'x'

          case (76)
             pattern = '"aaa\""""""" x'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'aaa""" x'

          case (77)
             pattern = '"aaa\"""""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa"""'
             expected_result(2) = 'x'

          case (78)
             pattern = '"aaa\""""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa""""'
             expected_result(2) = 'x'

          case (79)
             pattern = '"aaa\"""""""""" x'
             allocate(character(len=9) :: expected_result(1))
             expected_result(1) = 'aaa"""" x'

          case (80)
             pattern = '"aaa\""""""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa""""'
             expected_result(2) = 'x'

          case (81)
             pattern = '"aaa\"""""""""""" x'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'aaa"""""'
             expected_result(2) = 'x'

          case (82)
             pattern = '"aaa\\ x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'aaa\\ x'

          case (83)
             pattern = '"aaa\\" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = 'aaa\'
             expected_result(2) = 'x'

          case (84)
             pattern = '"aaa\\"" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa\"'
             expected_result(2) = 'x'

          case (85)
             pattern = '"aaa\\""" x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'aaa\" x'

          case (86)
             pattern = '"aaa\\"""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa\"'
             expected_result(2) = 'x'

          case (87)
             pattern = '"aaa\\""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa\""'
             expected_result(2) = 'x'

          case (88)
             pattern = '"aaa\\"""""" x'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'aaa\"" x'

          case (89)
             pattern = '"aaa\\""""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa\""'
             expected_result(2) = 'x'

          case (90)
             pattern = '"aaa\\"""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa\"""'
             expected_result(2) = 'x'

          case (91)
             pattern = '"aaa\\""""""""" x'
             allocate(character(len=9) :: expected_result(1))
             expected_result(1) = 'aaa\""" x'

          case (92)
             pattern = '"aaa\\"""""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa\"""'
             expected_result(2) = 'x'

          case (93)
             pattern = '"aaa\\""""""""""" x'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'aaa\""""'
             expected_result(2) = 'x'

          case (94)
             pattern = '"aaa\\"""""""""""" x'
             allocate(character(len=10) :: expected_result(1))
             expected_result(1) = 'aaa\"""" x'

          case (95)
             pattern = '"aaa\\\ x'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'aaa\\\ x'

          case (96)
             pattern = '"aaa\\\" x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'aaa\" x'

          case (97)
             pattern = '"aaa\\\"" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa\"'
             expected_result(2) = 'x'

          case (98)
             pattern = '"aaa\\\""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa\""'
             expected_result(2) = 'x'

          case (99)
             pattern = '"aaa\\\"""" x'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'aaa\"" x'

          case (100)
             pattern = '"aaa\\\""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa\""'
             expected_result(2) = 'x'

          case (101)
             pattern = '"aaa\\\"""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa\"""'
             expected_result(2) = 'x'

          case (102)
             pattern = '"aaa\\\""""""" x'
             allocate(character(len=9) :: expected_result(1))
             expected_result(1) = 'aaa\""" x'

          case (103)
             pattern = '"aaa\\\"""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa\"""'
             expected_result(2) = 'x'

          case (104)
             pattern = '"aaa\\\""""""""" x'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'aaa\""""'
             expected_result(2) = 'x'

          case (105)
             pattern = '"aaa\\\"""""""""" x'
             allocate(character(len=10) :: expected_result(1))
             expected_result(1) = 'aaa\"""" x'

          case (106)
             pattern = '"aaa\\\""""""""""" x'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'aaa\""""'
             expected_result(2) = 'x'

          case (107)
             pattern = '"aaa\\\"""""""""""" x'
             allocate(character(len=9) :: expected_result(2))
             expected_result(1) = 'aaa\"""""'
             expected_result(2) = 'x'

          case (108)
             pattern = '"aaa\\\\ x'
             allocate(character(len=9) :: expected_result(1))
             expected_result(1) = 'aaa\\\\ x'

          case (109)
             pattern = '"aaa\\\\" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'aaa\\'
             expected_result(2) = 'x'

          case (110)
             pattern = '"aaa\\\\"" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa\\"'
             expected_result(2) = 'x'

          case (111)
             pattern = '"aaa\\\\""" x'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'aaa\\" x'

          case (112)
             pattern = '"aaa\\\\"""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'aaa\\"'
             expected_result(2) = 'x'

          case (113)
             pattern = '"aaa\\\\""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa\\""'
             expected_result(2) = 'x'

          case (114)
             pattern = '"aaa\\\\"""""" x'
             allocate(character(len=9) :: expected_result(1))
             expected_result(1) = 'aaa\\"" x'

          case (115)
             pattern = '"aaa\\\\""""""" x'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'aaa\\""'
             expected_result(2) = 'x'

          case (116)
             pattern = '"aaa\\\\"""""""" x'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'aaa\\"""'
             expected_result(2) = 'x'

          case (117)
             pattern = '"aaa\\\\""""""""" x'
             allocate(character(len=10) :: expected_result(1))
             expected_result(1) = 'aaa\\""" x'

          case (118)
             pattern = '"aaa\\\\"""""""""" x'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'aaa\\"""'
             expected_result(2) = 'x'

          case (119)
             pattern = '"aaa\\\\""""""""""" x'
             allocate(character(len=9) :: expected_result(2))
             expected_result(1) = 'aaa\\""""'
             expected_result(2) = 'x'

          case (120)
             pattern = '"aaa\\\\"""""""""""" x'
             allocate(character(len=11) :: expected_result(1))
             expected_result(1) = 'aaa\\"""" x'

          case (121)
             pattern = '\ x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = '\'
             expected_result(2) = 'x'

          case (122)
             pattern = '\" x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = '"'
             expected_result(2) = 'x'

          case (123)
             pattern = '\"" x'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '" x'

          case (124)
             pattern = '\""" x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = '"'
             expected_result(2) = 'x'

          case (125)
             pattern = '\"""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '""'
             expected_result(2) = 'x'

          case (126)
             pattern = '\""""" x'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '"" x'

          case (127)
             pattern = '\"""""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '""'
             expected_result(2) = 'x'

          case (128)
             pattern = '\""""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '"""'
             expected_result(2) = 'x'

          case (129)
             pattern = '\"""""""" x'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = '""" x'

          case (130)
             pattern = '\""""""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '"""'
             expected_result(2) = 'x'

          case (131)
             pattern = '\"""""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '""""'
             expected_result(2) = 'x'

          case (132)
             pattern = '\""""""""""" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = '"""" x'

          case (133)
             pattern = '\"""""""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '""""'
             expected_result(2) = 'x'

          case (134)
             pattern = '\\ x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '\\'
             expected_result(2) = 'x'

          case (135)
             pattern = '\\" x'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '\ x'

          case (136)
             pattern = '\\"" x'
             allocate(character(len=1) :: expected_result(2))
             expected_result(1) = '\'
             expected_result(2) = 'x'

          case (137)
             pattern = '\\""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '\"'
             expected_result(2) = 'x'

          case (138)
             pattern = '\\"""" x'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '\" x'

          case (139)
             pattern = '\\""""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '\"'
             expected_result(2) = 'x'

          case (140)
             pattern = '\\"""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\""'
             expected_result(2) = 'x'

          case (141)
             pattern = '\\""""""" x'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = '\"" x'

          case (142)
             pattern = '\\"""""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\""'
             expected_result(2) = 'x'

          case (143)
             pattern = '\\""""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\"""'
             expected_result(2) = 'x'

          case (144)
             pattern = '\\"""""""""" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = '\""" x'

          case (145)
             pattern = '\\""""""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\"""'
             expected_result(2) = 'x'

          case (146)
             pattern = '\\"""""""""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = '\""""'
             expected_result(2) = 'x'

          case (147)
             pattern = '\\\ x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\\\'
             expected_result(2) = 'x'

          case (148)
             pattern = '\\\" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '\"'
             expected_result(2) = 'x'

          case (149)
             pattern = '\\\"" x'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '\" x'

          case (150)
             pattern = '\\\""" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '\"'
             expected_result(2) = 'x'

          case (151)
             pattern = '\\\"""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\""'
             expected_result(2) = 'x'

          case (152)
             pattern = '\\\""""" x'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = '\"" x'

          case (153)
             pattern = '\\\"""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\""'
             expected_result(2) = 'x'

          case (154)
             pattern = '\\\""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\"""'
             expected_result(2) = 'x'

          case (155)
             pattern = '\\\"""""""" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = '\""" x'

          case (156)
             pattern = '\\\""""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\"""'
             expected_result(2) = 'x'

          case (157)
             pattern = '\\\"""""""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = '\""""'
             expected_result(2) = 'x'

          case (158)
             pattern = '\\\""""""""""" x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = '\"""" x'

          case (159)
             pattern = '\\\"""""""""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = '\""""'
             expected_result(2) = 'x'

          case (160)
             pattern = '\\\\ x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\\\\'
             expected_result(2) = 'x'

          case (161)
             pattern = '\\\\" x'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '\\ x'

          case (162)
             pattern = '\\\\"" x'
             allocate(character(len=2) :: expected_result(2))
             expected_result(1) = '\\'
             expected_result(2) = 'x'

          case (163)
             pattern = '\\\\""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\\"'
             expected_result(2) = 'x'

          case (164)
             pattern = '\\\\"""" x'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = '\\" x'

          case (165)
             pattern = '\\\\""""" x'
             allocate(character(len=3) :: expected_result(2))
             expected_result(1) = '\\"'
             expected_result(2) = 'x'

          case (166)
             pattern = '\\\\"""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\\""'
             expected_result(2) = 'x'

          case (167)
             pattern = '\\\\""""""" x'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = '\\"" x'

          case (168)
             pattern = '\\\\"""""""" x'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = '\\""'
             expected_result(2) = 'x'

          case (169)
             pattern = '\\\\""""""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = '\\"""'
             expected_result(2) = 'x'

          case (170)
             pattern = '\\\\"""""""""" x'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = '\\""" x'

          case (171)
             pattern = '\\\\""""""""""" x'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = '\\"""'
             expected_result(2) = 'x'

          case (172)
             pattern = '\\\\"""""""""""" x'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = '\\""""'
             expected_result(2) = 'x'

          case (173)
             pattern = '"x"'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (174)
             pattern = '"^x"'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^x'

          case (175)
             pattern = '"^^x"'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '^^x'

          case (176)
             pattern = '"x'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (177)
             pattern = '"^x'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^x'

          case (178)
             pattern = '"^^x'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '^^x'

          case (179)
             pattern = '"'
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (180)
             pattern = '"^'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '^'

          case (181)
             pattern = '"^^'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^^'

          case (182)
             pattern = '"^ '
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^ '

          case (183)
             pattern = ':dir'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = ':dir'

          case (184)
             pattern = ';;;a,, b, c==='
             allocate(character(len=6) :: expected_result(3))
             expected_result(1) = ';;;a,,'
             expected_result(2) = 'b,'
             expected_result(3) = 'c==='

          case (185)
             pattern = '^;;a'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = '^;;a'

          case (186)
             pattern = 'a "<>||&&'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'a'
             expected_result(2) = '<>||&&'

          case (187)
             pattern = 'a "<>||&&^'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'a'
             expected_result(2) = '<>||&&^'

          case (188)
             pattern = 'a "<>||&&^^'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'a'
             expected_result(2) = '<>||&&^^'

          case (189)
             pattern = '"foo &whoami bar"'
             allocate(character(len=15) :: expected_result(1))
             expected_result(1) = 'foo &whoami bar'

          case (190)
             pattern = '^^'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^^'

          case (191)
             pattern = '"^"'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '^'

          case (192)
             pattern = '"^^"'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^^'

          case (193)
             pattern = 'foo^bar'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'foo^bar'

          case (194)
             pattern = 'foo^^bar'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'foo^^bar'

          case (195)
             pattern = '"foo^bar"'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'foo^bar'

          case (196)
             pattern = '"foo^^bar"'
             allocate(character(len=8) :: expected_result(1))
             expected_result(1) = 'foo^^bar'

          case (197)
             pattern = '"x"'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (198)
             pattern = '"^x"'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^x'

          case (199)
             pattern = '"^^x"'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '^^x'

          case (200)
             pattern = '"x'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = 'x'

          case (201)
             pattern = '"^x'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^x'

          case (202)
             pattern = '"^^x'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = '^^x'

          case (203)
             pattern = '"'
             allocate(character(len=0) :: expected_result(1))
             expected_result(1) = ''

          case (204)
             pattern = '"^'
             allocate(character(len=1) :: expected_result(1))
             expected_result(1) = '^'

          case (205)
             pattern = '"^^'
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^^'

          case (206)
             pattern = '"^ '
             allocate(character(len=2) :: expected_result(1))
             expected_result(1) = '^ '

          case (207)
             pattern = ':dir'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = ':dir'

          case (208)
             pattern = ';;;a,, b, c==='
             allocate(character(len=6) :: expected_result(3))
             expected_result(1) = ';;;a,,'
             expected_result(2) = 'b,'
             expected_result(3) = 'c==='

          case (209)
             pattern = 'a "<>||&&'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'a'
             expected_result(2) = '<>||&&'

          case (210)
             pattern = 'a "<>||&&^'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'a'
             expected_result(2) = '<>||&&^'

          case (211)
             pattern = 'a "<>||&&^^'
             allocate(character(len=8) :: expected_result(2))
             expected_result(1) = 'a'
             expected_result(2) = '<>||&&^^'

          case (212)
             pattern = 'foo'
             allocate(character(len=3) :: expected_result(1))
             expected_result(1) = 'foo'

          case (213)
             pattern = 'foo^'
             allocate(character(len=4) :: expected_result(1))
             expected_result(1) = 'foo^'

          case (214)
             pattern = 'foo^^'
             allocate(character(len=5) :: expected_result(1))
             expected_result(1) = 'foo^^'

          case (215)
             pattern = 'foo^^^'
             allocate(character(len=6) :: expected_result(1))
             expected_result(1) = 'foo^^^'

          case (216)
             pattern = 'foo^^^^'
             allocate(character(len=7) :: expected_result(1))
             expected_result(1) = 'foo^^^^'

          case (217)
             pattern = 'foo^ bar'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = 'foo^'
             expected_result(2) = 'bar'

          case (218)
             pattern = 'foo^^ bar'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'foo^^'
             expected_result(2) = 'bar'

          case (219)
             pattern = 'foo^^^ bar'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'foo^^^'
             expected_result(2) = 'bar'

          case (220)
             pattern = 'foo^^^^ bar'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'foo^^^^'
             expected_result(2) = 'bar'

          case (221)
             pattern = '"foo^" bar'
             allocate(character(len=4) :: expected_result(2))
             expected_result(1) = 'foo^'
             expected_result(2) = 'bar'

          case (222)
             pattern = '"foo^^" bar'
             allocate(character(len=5) :: expected_result(2))
             expected_result(1) = 'foo^^'
             expected_result(2) = 'bar'

          case (223)
             pattern = '"foo^^^" bar'
             allocate(character(len=6) :: expected_result(2))
             expected_result(1) = 'foo^^^'
             expected_result(2) = 'bar'

          case (224)
             pattern = '"foo^^^^" bar'
             allocate(character(len=7) :: expected_result(2))
             expected_result(1) = 'foo^^^^'
             expected_result(2) = 'bar'

          case default
              stop 'invalid mslex test ID'
        end select
        
        
    end subroutine get_mslex_test
        
    subroutine get_mslex_ucrt_test(id, pattern, expected_result)
        integer, intent(in) :: id
        character(:), allocatable, intent(out) :: pattern, expected_result(:)

        select case (id)
              case (1)
                 pattern = '"""""'
                 allocate(character(len=2) :: expected_result(1))
                 expected_result(1) = '""'

              case (2)
                 pattern = '"""""""'
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '"""'

              case (3)
                 pattern = '""""""""'
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '"""'

              case (4)
                 pattern = '"""""""""'
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '""""'

              case (5)
                 pattern = '""""""""""'
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '""""'

              case (6)
                 pattern = ' """""'
                 allocate(character(len=2) :: expected_result(1))
                 expected_result(1) = '""'

              case (7)
                 pattern = ' """""""'
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '"""'

              case (8)
                 pattern = ' """"""""'
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '"""'

              case (9)
                 pattern = ' """"""""""'
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '""""'

              case (10)
                 pattern = '""" '
                 allocate(character(len=2) :: expected_result(1))
                 expected_result(1) = '" '

              case (11)
                 pattern = '"""" '
                 allocate(character(len=1) :: expected_result(1))
                 expected_result(1) = '"'

              case (12)
                 pattern = '""""" '
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '"" '

              case (13)
                 pattern = '"""""" '
                 allocate(character(len=2) :: expected_result(1))
                 expected_result(1) = '""'

              case (14)
                 pattern = '""""""" '
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '""" '

              case (15)
                 pattern = '"""""""" '
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '"""'

              case (16)
                 pattern = '""""""""" '
                 allocate(character(len=5) :: expected_result(1))
                 expected_result(1) = '"""" '

              case (17)
                 pattern = '"""""""""" '
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '""""'

              case (18)
                 pattern = '""" x'
                 allocate(character(len=3) :: expected_result(1))
                 expected_result(1) = '" x'

              case (19)
                 pattern = '"""" x'
                 allocate(character(len=1) :: expected_result(2))
                 expected_result(1) = '"'
                 expected_result(2) = 'x'

              case (20)
                 pattern = '""""" x'
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '"" x'

              case (21)
                 pattern = '"""""" x'
                 allocate(character(len=2) :: expected_result(2))
                 expected_result(1) = '""'
                 expected_result(2) = 'x'

              case (22)
                 pattern = '""""""" x'
                 allocate(character(len=5) :: expected_result(1))
                 expected_result(1) = '""" x'

              case (23)
                 pattern = '"""""""" x'
                 allocate(character(len=3) :: expected_result(2))
                 expected_result(1) = '"""'
                 expected_result(2) = 'x'

              case (24)
                 pattern = '""""""""" x'
                 allocate(character(len=6) :: expected_result(1))
                 expected_result(1) = '"""" x'

              case (25)
                 pattern = '"""""""""" x'
                 allocate(character(len=4) :: expected_result(2))
                 expected_result(1) = '""""'
                 expected_result(2) = 'x'

              case (26)
                 pattern = '""""""""""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = '""""" x'

              case (27)
                 pattern = '"""""""""""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = '"""""'
                 expected_result(2) = 'x'

              case (28)
                 pattern = '""""""""""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = '"""""" x'

              case (29)
                 pattern = '"aaa"" x'
                 allocate(character(len=6) :: expected_result(1))
                 expected_result(1) = 'aaa" x'

              case (30)
                 pattern = '"aaa""" x'
                 allocate(character(len=4) :: expected_result(2))
                 expected_result(1) = 'aaa"'
                 expected_result(2) = 'x'

              case (31)
                 pattern = '"aaa"""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = 'aaa"" x'

              case (32)
                 pattern = '"aaa"""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = 'aaa""" x'

              case (33)
                 pattern = '"aaa""""""" x'
                 allocate(character(len=6) :: expected_result(2))
                 expected_result(1) = 'aaa"""'
                 expected_result(2) = 'x'

              case (34)
                 pattern = '"aaa"""""""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = 'aaa"""" x'

              case (35)
                 pattern = '"aaa""""""""" x'
                 allocate(character(len=7) :: expected_result(2))
                 expected_result(1) = 'aaa""""'
                 expected_result(2) = 'x'

              case (36)
                 pattern = '"aaa"""""""""" x'
                 allocate(character(len=10) :: expected_result(1))
                 expected_result(1) = 'aaa""""" x'

              case (37)
                 pattern = '"aaa""""""""""" x'
                 allocate(character(len=8) :: expected_result(2))
                 expected_result(1) = 'aaa"""""'
                 expected_result(2) = 'x'

              case (38)
                 pattern = '"aaa"""""""""""" x'
                 allocate(character(len=11) :: expected_result(1))
                 expected_result(1) = 'aaa"""""" x'

              case (39)
                 pattern = '"aaa\""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = 'aaa"" x'

              case (40)
                 pattern = '"aaa\"""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = 'aaa""'
                 expected_result(2) = 'x'

              case (41)
                 pattern = '"aaa\""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = 'aaa""" x'

              case (42)
                 pattern = '"aaa\""""""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = 'aaa"""" x'

              case (43)
                 pattern = '"aaa\"""""""" x'
                 allocate(character(len=7) :: expected_result(2))
                 expected_result(1) = 'aaa""""'
                 expected_result(2) = 'x'

              case (44)
                 pattern = '"aaa\""""""""" x'
                 allocate(character(len=10) :: expected_result(1))
                 expected_result(1) = 'aaa""""" x'

              case (45)
                 pattern = '"aaa\"""""""""" x'
                 allocate(character(len=8) :: expected_result(2))
                 expected_result(1) = 'aaa"""""'
                 expected_result(2) = 'x'

              case (46)
                 pattern = '"aaa\""""""""""" x'
                 allocate(character(len=11) :: expected_result(1))
                 expected_result(1) = 'aaa"""""" x'

              case (47)
                 pattern = '"aaa\"""""""""""" x'
                 allocate(character(len=9) :: expected_result(2))
                 expected_result(1) = 'aaa""""""'
                 expected_result(2) = 'x'

              case (48)
                 pattern = '"aaa\\"" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = 'aaa\" x'

              case (49)
                 pattern = '"aaa\\""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = 'aaa\"'
                 expected_result(2) = 'x'

              case (50)
                 pattern = '"aaa\\"""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = 'aaa\"" x'

              case (51)
                 pattern = '"aaa\\"""""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = 'aaa\""" x'

              case (52)
                 pattern = '"aaa\\""""""" x'
                 allocate(character(len=7) :: expected_result(2))
                 expected_result(1) = 'aaa\"""'
                 expected_result(2) = 'x'

              case (53)
                 pattern = '"aaa\\"""""""" x'
                 allocate(character(len=10) :: expected_result(1))
                 expected_result(1) = 'aaa\"""" x'

              case (54)
                 pattern = '"aaa\\""""""""" x'
                 allocate(character(len=8) :: expected_result(2))
                 expected_result(1) = 'aaa\""""'
                 expected_result(2) = 'x'

              case (55)
                 pattern = '"aaa\\"""""""""" x'
                 allocate(character(len=11) :: expected_result(1))
                 expected_result(1) = 'aaa\""""" x'

              case (56)
                 pattern = '"aaa\\""""""""""" x'
                 allocate(character(len=9) :: expected_result(2))
                 expected_result(1) = 'aaa\"""""'
                 expected_result(2) = 'x'

              case (57)
                 pattern = '"aaa\\"""""""""""" x'
                 allocate(character(len=12) :: expected_result(1))
                 expected_result(1) = 'aaa\"""""" x'

              case (58)
                 pattern = '"aaa\\\""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = 'aaa\"" x'

              case (59)
                 pattern = '"aaa\\\"""" x'
                 allocate(character(len=6) :: expected_result(2))
                 expected_result(1) = 'aaa\""'
                 expected_result(2) = 'x'

              case (60)
                 pattern = '"aaa\\\""""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = 'aaa\""" x'

              case (61)
                 pattern = '"aaa\\\""""""" x'
                 allocate(character(len=10) :: expected_result(1))
                 expected_result(1) = 'aaa\"""" x'

              case (62)
                 pattern = '"aaa\\\"""""""" x'
                 allocate(character(len=8) :: expected_result(2))
                 expected_result(1) = 'aaa\""""'
                 expected_result(2) = 'x'

              case (63)
                 pattern = '"aaa\\\""""""""" x'
                 allocate(character(len=11) :: expected_result(1))
                 expected_result(1) = 'aaa\""""" x'

              case (64)
                 pattern = '"aaa\\\"""""""""" x'
                 allocate(character(len=9) :: expected_result(2))
                 expected_result(1) = 'aaa\"""""'
                 expected_result(2) = 'x'

              case (65)
                 pattern = '"aaa\\\""""""""""" x'
                 allocate(character(len=12) :: expected_result(1))
                 expected_result(1) = 'aaa\"""""" x'

              case (66)
                 pattern = '"aaa\\\"""""""""""" x'
                 allocate(character(len=10) :: expected_result(2))
                 expected_result(1) = 'aaa\""""""'
                 expected_result(2) = 'x'

              case (67)
                 pattern = '"aaa\\\\"" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = 'aaa\\" x'

              case (68)
                 pattern = '"aaa\\\\""" x'
                 allocate(character(len=6) :: expected_result(2))
                 expected_result(1) = 'aaa\\"'
                 expected_result(2) = 'x'

              case (69)
                 pattern = '"aaa\\\\"""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = 'aaa\\"" x'

              case (70)
                 pattern = '"aaa\\\\"""""" x'
                 allocate(character(len=10) :: expected_result(1))
                 expected_result(1) = 'aaa\\""" x'

              case (71)
                 pattern = '"aaa\\\\""""""" x'
                 allocate(character(len=8) :: expected_result(2))
                 expected_result(1) = 'aaa\\"""'
                 expected_result(2) = 'x'

              case (72)
                 pattern = '"aaa\\\\"""""""" x'
                 allocate(character(len=11) :: expected_result(1))
                 expected_result(1) = 'aaa\\"""" x'

              case (73)
                 pattern = '"aaa\\\\""""""""" x'
                 allocate(character(len=9) :: expected_result(2))
                 expected_result(1) = 'aaa\\""""'
                 expected_result(2) = 'x'

              case (74)
                 pattern = '"aaa\\\\"""""""""" x'
                 allocate(character(len=12) :: expected_result(1))
                 expected_result(1) = 'aaa\\""""" x'

              case (75)
                 pattern = '"aaa\\\\""""""""""" x'
                 allocate(character(len=10) :: expected_result(2))
                 expected_result(1) = 'aaa\\"""""'
                 expected_result(2) = 'x'

              case (76)
                 pattern = '"aaa\\\\"""""""""""" x'
                 allocate(character(len=13) :: expected_result(1))
                 expected_result(1) = 'aaa\\"""""" x'

              case (77)
                 pattern = '\"""" x'
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '"" x'

              case (78)
                 pattern = '\""""" x'
                 allocate(character(len=2) :: expected_result(2))
                 expected_result(1) = '""'
                 expected_result(2) = 'x'

              case (79)
                 pattern = '\"""""" x'
                 allocate(character(len=5) :: expected_result(1))
                 expected_result(1) = '""" x'

              case (80)
                 pattern = '\"""""""" x'
                 allocate(character(len=6) :: expected_result(1))
                 expected_result(1) = '"""" x'

              case (81)
                 pattern = '\""""""""" x'
                 allocate(character(len=4) :: expected_result(2))
                 expected_result(1) = '""""'
                 expected_result(2) = 'x'

              case (82)
                 pattern = '\"""""""""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = '""""" x'

              case (83)
                 pattern = '\""""""""""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = '"""""'
                 expected_result(2) = 'x'

              case (84)
                 pattern = '\"""""""""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = '"""""" x'

              case (85)
                 pattern = '\\""" x'
                 allocate(character(len=4) :: expected_result(1))
                 expected_result(1) = '\" x'

              case (86)
                 pattern = '\\"""" x'
                 allocate(character(len=2) :: expected_result(2))
                 expected_result(1) = '\"'
                 expected_result(2) = 'x'

              case (87)
                 pattern = '\\""""" x'
                 allocate(character(len=5) :: expected_result(1))
                 expected_result(1) = '\"" x'

              case (88)
                 pattern = '\\""""""" x'
                 allocate(character(len=6) :: expected_result(1))
                 expected_result(1) = '\""" x'

              case (89)
                 pattern = '\\"""""""" x'
                 allocate(character(len=4) :: expected_result(2))
                 expected_result(1) = '\"""'
                 expected_result(2) = 'x'

              case (90)
                 pattern = '\\""""""""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = '\"""" x'

              case (91)
                 pattern = '\\"""""""""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = '\""""'
                 expected_result(2) = 'x'

              case (92)
                 pattern = '\\""""""""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = '\""""" x'

              case (93)
                 pattern = '\\"""""""""""" x'
                 allocate(character(len=6) :: expected_result(2))
                 expected_result(1) = '\"""""'
                 expected_result(2) = 'x'

              case (94)
                 pattern = '\\\"""" x'
                 allocate(character(len=5) :: expected_result(1))
                 expected_result(1) = '\"" x'

              case (95)
                 pattern = '\\\""""" x'
                 allocate(character(len=3) :: expected_result(2))
                 expected_result(1) = '\""'
                 expected_result(2) = 'x'

              case (96)
                 pattern = '\\\"""""" x'
                 allocate(character(len=6) :: expected_result(1))
                 expected_result(1) = '\""" x'

              case (97)
                 pattern = '\\\"""""""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = '\"""" x'

              case (98)
                 pattern = '\\\""""""""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = '\""""'
                 expected_result(2) = 'x'

              case (99)
                 pattern = '\\\"""""""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = '\""""" x'

              case (100)
                 pattern = '\\\""""""""""" x'
                 allocate(character(len=6) :: expected_result(2))
                 expected_result(1) = '\"""""'
                 expected_result(2) = 'x'

              case (101)
                 pattern = '\\\"""""""""""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = '\"""""" x'

              case (102)
                 pattern = '\\\\""" x'
                 allocate(character(len=5) :: expected_result(1))
                 expected_result(1) = '\\" x'

              case (103)
                 pattern = '\\\\"""" x'
                 allocate(character(len=3) :: expected_result(2))
                 expected_result(1) = '\\"'
                 expected_result(2) = 'x'

              case (104)
                 pattern = '\\\\""""" x'
                 allocate(character(len=6) :: expected_result(1))
                 expected_result(1) = '\\"" x'

              case (105)
                 pattern = '\\\\""""""" x'
                 allocate(character(len=7) :: expected_result(1))
                 expected_result(1) = '\\""" x'

              case (106)
                 pattern = '\\\\"""""""" x'
                 allocate(character(len=5) :: expected_result(2))
                 expected_result(1) = '\\"""'
                 expected_result(2) = 'x'

              case (107)
                 pattern = '\\\\""""""""" x'
                 allocate(character(len=8) :: expected_result(1))
                 expected_result(1) = '\\"""" x'

              case (108)
                 pattern = '\\\\"""""""""" x'
                 allocate(character(len=6) :: expected_result(2))
                 expected_result(1) = '\\""""'
                 expected_result(2) = 'x'

              case (109)
                 pattern = '\\\\""""""""""" x'
                 allocate(character(len=9) :: expected_result(1))
                 expected_result(1) = '\\""""" x'

              case (110)
                 pattern = '\\\\"""""""""""" x'
                 allocate(character(len=7) :: expected_result(2))
                 expected_result(1) = '\\"""""'
                 expected_result(2) = 'x'



          case default
             stop 'invalid ucrt test ID'
        end select

    end subroutine get_mslex_ucrt_test
        
        
    subroutine get_mslex_pretty_example(id, pattern, expected_result)
        integer, intent(in) :: id
        character(:), allocatable, intent(out) :: pattern, expected_result

        select case (id)
          case (1)
             pattern = 'c:\Program Files\FooBar'
             expected_result = '"c:\Program Files\FooBar"'
          case (2)
             pattern = 'c:\Program Files (x86)\FooBar'
             expected_result = '"c:\Program Files (x86)\FooBar"'
          case (3)
             pattern = '^'
             expected_result = '^^'
          case (4)
             pattern = ' ^'
             expected_result = '" ^"'
          case (5)
             pattern = '&'
             expected_result = '^&'
          case (6)
             pattern = '!'
             expected_result = '^!'
          case (7)
             pattern = '%foo%'
             expected_result = '^%foo^%'
          case (8)
             pattern = '!foo!'
             expected_result = '^!foo^!'
          case (9)
             pattern = 'foo bar!'
             expected_result = '"foo bar"^!'
          case (10)
             pattern = '!foo bar!'
             expected_result = '^!"foo bar"^!'
          case (11)
             pattern = 'foo\\bar\\baz\\'
             expected_result = 'foo\\bar\\baz\\'
          case (12)
             pattern = 'foo bar\\baz\\'
             expected_result = '"foo bar\\baz\\\\"'
          case (13)
             pattern = 'foo () bar\baz\'
             expected_result = '"foo () bar\baz\\"'
          case (14)
             pattern = 'foo () bar\baz\\'
             expected_result = '""foo () bar\baz\\\\""'
          case (15)
             pattern = 'foo () bar\baz\\\'
             expected_result = '""foo () bar\baz\\\\\\""'
          case (16)
             pattern = 'foo () bar\baz\\\\'
             expected_result = '""foo () bar\baz\\\\\\\\""'
          case (17)
             pattern = 'foo\bar! baz'
             expected_result = 'foo\bar^!"" baz""'
          case (18)
             pattern = 'x\!'
             expected_result = 'x\^!'
          case (19)
             pattern = 'foo\'
             expected_result = 'foo\'
          case (20)
             pattern = '\'
             expected_result = '\'
          case (21)
             pattern = '\'
             expected_result = '\'
          case (22)
             pattern = 'foo'
             expected_result = 'foo'
          case (23)
             pattern = 'foo\'
             expected_result = 'foo\'
          case (24)
             pattern = 'foo!'
             expected_result = 'foo!'
          case (25)
             pattern = 'foo bar'
             expected_result = '""foo bar""'
          case (26)
             pattern = 'foo\bar'
             expected_result = 'foo\bar'
          case (27)
             pattern = 'foo""bar'
             expected_result = 'foo\\\""bar'
          case default
             pattern = ''
             expected_result = ''
        end select
    end subroutine get_mslex_pretty_example

    subroutine get_mslex_not_cmd_example(id, pattern, expected_result)
        integer, intent(in) :: id
        character(:), allocatable, intent(out) :: pattern, expected_result

        select case (id)
          case (1)
             pattern = '\'
             expected_result = '\'
          case (2)
             pattern = 'foo'
             expected_result = 'foo'
          case (3)
             pattern = 'foo\'
             expected_result = 'foo\'
          case (4)
             pattern = 'foo!'
             expected_result = 'foo!'
          case (5)
             pattern = 'foo bar'
             expected_result = '"foo bar"'
          case (6)
             pattern = 'foo\bar'
             expected_result = 'foo\bar'
          case (7)
             pattern = 'foo"bar'
             expected_result = 'foo\"bar'
          case default
             pattern = ''
             expected_result = ''
        end select
    end subroutine get_mslex_not_cmd_example
      
end program shlex_tests
