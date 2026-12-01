program max_3

    implicit none

    integer :: io, ios, x, i, j, k, m
    integer :: com(3)
    integer, allocatable :: output(:), counts(:)
    logical, allocatable :: used(:)

    open(newunit=io, file="input.txt", status="old", action="read", iostat=ios)
    if (ios /= 0) stop 'invalid file'

    x = 0
    do
      read(io, *, iostat=ios) i
      if (ios /= 0) exit
      x = x + 1
    end do

    allocate(output(x))
    rewind(io)
    do i = 1, x
      read(io, *) output(i)
    end do
    close(io)

!    print *, "Truncated output (check)"
!    print *, output(1:10:1)

     allocate(used(size(output)), counts(size(output)))
     used = .false.
     com = 0
     
     do i = 1, size(output)
       counts(i) = count(output == output(i))
     end do

     do j = 1, 3
       k = maxloc(counts, dim=1, mask=.not. used)
       com(j) = output(k)
       used = used .or. (output == output(k))
    end do

!    print *, "Common list (check)"
!    print *, com

    m = com(1) * com(2) * com(3)
    print *, m
end program max_3
