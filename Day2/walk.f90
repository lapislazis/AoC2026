program walk1

    implicit none

    integer io, x, i, j, k, s
    character(len=1), allocatable :: output(:), pattern(:)
    character(len=1) :: p(6) = ['r', 'o', 'y', 'g', 'b', 'v']

    open(newunit=io, file="input.txt", status="old", action="read", access="stream")

    inquire(unit=io, size=x)

    allocate(output(x))
    read(io) output
    close(io)

    allocate(pattern(x*6))
    do i = 1, size(pattern) / size(p)
      do j = 1, size(p)
        k = (i - 1) * size(p) + j
        if (k > size(pattern)) exit
        pattern(k) = p(j)
      end do
    end do

!   print *, "Truncated list check"
!   print *, p
!   print *, x
!   print *, pattern(1:20:1)

    j = 1
    k = 0
    do i = 1, size(output) - 1 ! F***KING NEWLINE!!!
      s = j
      j = j + 1
      do
        if (j > size(pattern)) then
            print *, iachar(output(i)), "at i =", i, "of", size(output)
            error stop
        end if
        if (pattern(j) == output(i)) exit
        j = j + 1
      end do
      k = k + (j - s)
    end do

    print *, k

end program walk1

        

