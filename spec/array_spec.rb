require "fortio-namelist"
require "rspec-power_assert"

describe "FortIO::Namelist" do
  
  example "array stream" do 
    input = %{
&example
  v1 = 1,2,3,4,5,
  v2 = 6,7,8,9,10,
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [1,2,3,4,5]  }
    is_asserted_by { nml[:example][:v2] == [6,7,8,9,10]  }
  end

  example "array sequence" do 
    input = %{
&example v1 = 1,2,3,4,5, v2 = 6,7,8,9,10, /
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [1,2,3,4,5]  }
    is_asserted_by { nml[:example][:v2] == [6,7,8,9,10]  }
  end

  example "array index" do 
    input = %{
&example
  v1(1) = 1
  v1(2) = 2
  v1(3) = 3
  v1(4) = 4
  v1(5) = 5
  v2(1:2) = 6,7
  v2(3:5) = 8,9,10,
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [1,2,3,4,5]  }
    is_asserted_by { nml[:example][:v2] == [6,7,8,9,10]  }
  end

  example "array partial" do 
    input = %{
&example
  v1(2) = 2
  v1(5) = 5
  v2(3:5) = 8,9,10,
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [nil,2,nil,nil,5]  }
    is_asserted_by { nml[:example][:v2] == [nil,nil,8,9,10]  }
  end

  example "array extend" do 
    input = %{
&example
  v1(2) = 2,3,4,5
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [nil,2,3,4,5]  }
  end

  example "array reputation" do 
    input = %{
&example
  v1(1:5) = 2,4*2
  v2(2) = 4*2
  v3 = 5*.true.
  v4 = 5 * f
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [2,2,2,2,2]  }
    is_asserted_by { nml[:example][:v2] == [nil,2,2,2,2]  }
    is_asserted_by { nml[:example][:v3] == [true]*5  }
    is_asserted_by { nml[:example][:v4] == [false]*5  }
  end

  example "subscripted assignment into an existing array keeps the other elements" do
    input = %{
&example
  v1 = 1,2,3,4,5
  v1(2:3) = 9
  v2 = 1,2,3,4,5
  v2(2:3) = 8,9
  v3 = 1,2,3,4,5
  v3(2,3) = 9
  v4 = 1,2,3,4,5
  v4(4) = 7,8,9
  v5(2:4) = 3*0
  v5(1:3) = 1
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml[:example][:v1] == [1,9,3,4,5] }
    is_asserted_by { nml[:example][:v2] == [1,8,9,4,5] }
    is_asserted_by { nml[:example][:v3] == [1,9,3,4,5] }
    is_asserted_by { nml[:example][:v4] == [1,2,3,7,8,9] }
    is_asserted_by { nml[:example][:v5] == [1,0,0,0] }
  end

  example "multi-dimensional subscripts store flat from the first subscript" do
    input = %{
&example
  v1(2,3) = 5
  v2(1,2,3) = 5
  v3(1:2,3) = 5, 6
  v4(1:2,1:2) = 1, 2, 3, 4
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml[:example][:v1] == [nil,5] }
    is_asserted_by { nml[:example][:v2] == [5] }
    is_asserted_by { nml[:example][:v3] == [5,6] }
    is_asserted_by { nml[:example][:v4] == [1,2,3,4] }
  end

  example "more values than the subscript range has elements" do
    input = %{
&example
  v1 = 1,2,3,4,5
  v1(2:3) = 7,8,9
/
    }
    expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError, /3 values for the 2 elements of subscript range 2:3/)
  end

  example "array of string" do 
    input = %{
&example
  v1 = "a",'b',"c"
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == ["a","b","c"]  }
  end

  example "array starting with a null value" do
    input = %{
&example
  v1 = , 1
  v2 = , 1, 2
  v3 = , 'a'
  v4 = ,
       4
  v5(2) = , 5
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml[:example][:v1] == [nil, 1] }
    is_asserted_by { nml[:example][:v2] == [nil, 1, 2] }
    is_asserted_by { nml[:example][:v3] == [nil, "a"] }
    is_asserted_by { nml[:example][:v4] == [nil, 4] }
    is_asserted_by { nml[:example][:v5] == [nil, nil, 5] }
  end

  example "array of logicals written as bare t and f" do
    input = %{
&example
  v1 = t, f
  v2 = .true., .t, t, T        ! logical true
  v3 = .false., .f, f, F       ! logical false
  v4 = t, f,
       t
  v5 = 2*t, f
  v6 = 1, t, t = 3, f = 4
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml[:example][:v1] == [true, false] }
    is_asserted_by { nml[:example][:v2] == [true, true, true, true] }
    is_asserted_by { nml[:example][:v3] == [false, false, false, false] }
    is_asserted_by { nml[:example][:v4] == [true, false, true] }
    is_asserted_by { nml[:example][:v5] == [true, true, false] }
    is_asserted_by { nml[:example][:v6] == [1, true] }
    is_asserted_by { nml[:example][:t] == 3 }
    is_asserted_by { nml[:example][:f] == 4 }
  end

  example "array of identifier" do 
    input = %{
&example
  v1 = a, b, c
/
    }
    expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError)
  end

  example "array of identifier 2" do 
    input = %{
&example
  v1 = a, 0_b, _c
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == ["a","0_b","_c"]  }
  end

  example "don't permit to mix identifier and string in array stream" do 
    input = %{
&example
  v1 = "a", b, "c"
/
    }
    expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError)
  end

  example "don't permit to mix identifier and string in array stream 2" do 
    input = %{
&example
  v1 = a, "b", c
/
    }
    expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError)
  end

  example "empty element" do 
    input = %{
&example
  v1 = , , 3, , 5,
  v2 = , , 3, , 5
/
    }
    nml = FortIO::Namelist.parse(input)
    is_asserted_by { nml.has_key? :example  }
    is_asserted_by { nml[:example].is_a? Hash  }
    is_asserted_by { nml[:example][:v1] == [nil, nil, 3, nil, 5]  }
    is_asserted_by { nml[:example][:v2] == [nil, nil, 3, nil, 5]  }
  end


  example "array subscript below 1 is rejected" do
    ["&example\n  v1(0) = 7\n/\n",
     "&example\n  v1 = 1, 2, 3\n  v1(0) = 7\n/\n",
     "&example\n  v1(-1) = 7\n/\n"].each do |input|
      expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError, /subscript/)
    end
  end

  example "array subscript range ending before it starts is rejected" do
    input = "&example\n  v1(5:3) = 7\n/\n"
    expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError, /range/)
  end

  example "negative repeat count is rejected" do
    input = "&example\n  v1 = -3*1.5\n/\n"
    expect { FortIO::Namelist.parse(input) }.to raise_error(RuntimeError, /repeat count/)
  end

  example "zero repeat count gives no element" do
    nml = FortIO::Namelist.parse("&example\n  v1 = 0*1.5\n/\n")
    is_asserted_by { nml[:example][:v1] == [] }
  end

  example "subscript and repeat count are limited by max_array_size" do
    limit = FortIO::Namelist.max_array_size
    begin
      FortIO::Namelist.max_array_size = 100
      is_asserted_by { FortIO::Namelist.parse("&example\n  v1(100) = 7\n/\n")[:example][:v1].size == 100 }
      expect {
        FortIO::Namelist.parse("&example\n  v1(101) = 7\n/\n")
      }.to raise_error(RuntimeError, /max_array_size/)
      expect {
        FortIO::Namelist.parse("&example\n  v1 = 101*1.5\n/\n")
      }.to raise_error(RuntimeError, /max_array_size/)
    ensure
      FortIO::Namelist.max_array_size = limit
    end
  end

end
