##
# Time ISO Test

assert('Time.new', '15.2.3.3.3') do
  assert_equal(Time, Time.new.class)
end

assert('Time', '15.2.19') do
  assert_equal(Class, Time.class)
end

assert('Time.at', '15.2.19.6.1') do
  assert_kind_of(Time, Time.at(1300000000.0))

  skip unless Object.const_defined?(:Float)
  assert_raise(FloatDomainError) { Time.at(Float::NAN) }
  assert_raise(FloatDomainError) { Time.at(Float::INFINITY) }
  assert_raise(FloatDomainError) { Time.at(-Float::INFINITY) }
  assert_raise(FloatDomainError) { Time.at(0, Float::NAN) }
  assert_raise(FloatDomainError) { Time.at(0, Float::INFINITY) }
  assert_raise(FloatDomainError) { Time.at(0, -Float::INFINITY) }
end

assert('Time.at with a Time') do
  t = Time.at(1300000000, 123456)
  u = Time.at(t)
  assert_equal t, u
  assert_false t.equal?(u)
  assert_equal 123456, u.usec
  assert_false u.utc?

  u = Time.at(t.dup.utc)
  assert_equal t, u
  assert_true u.utc?
  assert_equal 7, u.hour

  c = Class.new(Time)
  assert_equal c, c.at(t).class

  assert_raise(TypeError) { Time.at(t, 1) }
  assert_raise(TypeError) { Time.at(1, t) }

  if Object.const_defined?(:Float)
    assert_equal 1500, Time.at(Time.at(1, 1.5)).nsec
  end
end

assert('Time.at with a fractional microsecond argument') do
  skip unless Object.const_defined?(:Float)
  t = Time.at(1, 999999.5)
  assert_equal 1, t.to_i
  assert_equal 999999, t.usec
  assert_equal 999999500, t.nsec
  assert_equal 500, Time.at(1, 0.5).nsec
  assert_equal 1500, Time.at(1, 1.5).nsec
  assert_equal 0, Time.at(1, -0.5).to_i
  assert_equal 999999500, Time.at(1, -0.5).nsec
end

assert('Time.at, Time#+ and Time#- keep the nanoseconds of a Float') do
  skip unless Object.const_defined?(:Float)
  f = 0.001953125 # 2.0**-9, 1953125 nanoseconds
  assert_equal 1953125, Time.at(f).nsec
  assert_equal 1953625, Time.at(f, 0.5).nsec
  t = Time.at(5 - f)
  assert_equal [4, 998046875], [t.to_i, t.nsec]

  t = Time.at(5, 1)
  assert_equal 1954125, (t + f).nsec
  assert_equal [4, 998047875], [(t - f).to_i, (t - f).nsec]
  assert_equal t, t + f - f

  # less than a microsecond
  t += 0.0000005
  assert_operator t, :>, Time.at(5, 1)
  assert_operator t, :<, Time.at(5, 2)
end

assert('Time.gm', '15.2.19.6.2') do
  t = Time.gm(2012, 9, 23)
  assert_operator(2012, :eql?, t.year)
  assert_operator(   9, :eql?, t.month)
  assert_operator(  23, :eql?, t.day)
  assert_operator(   0, :eql?, t.hour)
  assert_operator(   0, :eql?, t.min)
  assert_operator(   0, :eql?, t.sec)
  assert_operator(   0, :eql?, t.usec)
end

assert('Time.gm, .local and .new keep the fraction of a second') do
  skip unless Object.const_defined?(:Float)
  [:gm, :local, :new].each do |m|
    t = Time.__send__(m, 2024, 1, 2, 3, 4, 5.25)
    assert_equal [5, 250_000_000], [t.sec, t.nsec]
    # the microseconds stand for the fraction when they are given
    t = Time.__send__(m, 2024, 1, 2, 3, 4, 5.25, 7.5)
    assert_equal [5, 7_500], [t.sec, t.nsec]
    assert_equal 0, Time.__send__(m, 2024, 1, 2, 3, 4, 5.25, 0).nsec
  end

  assert_equal(-0.5, Time.gm(1969, 12, 31, 23, 59, 59.5).to_f)
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, -0.5) }
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, 0, -0.5) }
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, 61.5) }
  assert_raise(RangeError) { Time.gm(2024, 1, 1, 0, 0, Float::INFINITY) }
end

assert('Time.gm keeps the fraction of a Rational second') do
  t = Time.gm(2024, 1, 2, 3, 4, Rational(11, 2))
  assert_equal [5, 500_000_000], [t.sec, t.nsec]
  assert_equal 7_500, Time.gm(2024, 1, 2, 3, 4, 5, Rational(15, 2)).nsec
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, Rational(-1, 2)) }
  # the nanoseconds fit mrb_int where the numerator times 10**9 does not
  assert_equal 700_000_000, Time.gm(2024, 1, 1, 0, 0, Rational(7, 10)).nsec
end

assert('Time#initialize refused leaves the time as it was') do
  t = Time.gm(2024, 1, 2)
  assert_raise(TypeError) { t.__send__(:initialize, 2024, 1, 1, 0, 0, nil) }
  assert_raise(ArgumentError) { t.__send__(:initialize, 2024, 13) }
  assert_equal 2, t.day
end

assert('Time.gm refuses microseconds outside a second') do
  assert_equal(999_999, Time.gm(2024, 1, 1, 0, 0, 0, 999_999).usec)
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, 0, 1_000_000) }
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, 0, -1) }
  # converting these to nanoseconds used to overflow a 32-bit and a 64-bit
  # mrb_int; one too wide for mrb_int is refused before it gets that far
  assert_raise(ArgumentError) { Time.gm(2024, 1, 1, 0, 0, 0, 0x7fffffff) }
  assert_raise(ArgumentError, RangeError) { Time.gm(2024, 1, 1, 0, 0, 0, 10**16) }
  assert_raise(ArgumentError) { Time.local(2024, 1, 1, 0, 0, 0, 1_000_000) }
end

assert('Time.local', '15.2.19.6.3') do
  t = Time.local(2014, 12, 27, 18)
  assert_operator(2014, :eql?, t.year)
  assert_operator(  12, :eql?, t.month)
  assert_operator(  27, :eql?, t.day)
  assert_operator(  18, :eql?, t.hour)
  assert_operator(   0, :eql?, t.min)
  assert_operator(   0, :eql?, t.sec)
  assert_operator(   0, :eql?, t.usec)
end

assert('Time.mktime', '15.2.19.6.4') do
  t = Time.mktime(2013, 10, 4, 6, 15, 58, 3485)
  assert_operator(2013, :eql?, t.year)
  assert_operator(  10, :eql?, t.month)
  assert_operator(   4, :eql?, t.day)
  assert_operator(   6, :eql?, t.hour)
  assert_operator(  15, :eql?, t.min)
  assert_operator(  58, :eql?, t.sec)
  assert_operator(3485, :eql?, t.usec)
end

assert('Time.now', '15.2.19.6.5') do
  assert_equal(Time, Time.now.class)
end

assert('Time.utc', '15.2.19.6.6') do
  t = Time.utc(2034)
  assert_operator(2034, :eql?, t.year)
  assert_operator(   1, :eql?, t.month)
  assert_operator(   1, :eql?, t.day)
  assert_operator(   0, :eql?, t.hour)
  assert_operator(   0, :eql?, t.min)
  assert_operator(   0, :eql?, t.sec)
  assert_operator(   0, :eql?, t.usec)
end

assert('Time#+', '15.2.19.7.1') do
  t1 = Time.at(1300000000)
  t2 = t1.+(60)

  assert_equal("Sun Mar 13 07:07:40 2011", t2.utc.asctime)

  skip unless Object.const_defined?(:Float)
  assert_raise(FloatDomainError) { Time.at(0) + Float::NAN }
  assert_raise(FloatDomainError) { Time.at(0) + Float::INFINITY }
  assert_raise(FloatDomainError) { Time.at(0) + -Float::INFINITY }
end

assert('Time#-', '15.2.19.7.2') do
  t1 = Time.at(1300000000)
  t2 = t1.-(60)

  assert_equal("Sun Mar 13 07:05:40 2011", t2.utc.asctime)

  skip unless Object.const_defined?(:Float)
  assert_equal(-0.000001, Time.at(1, 999999) - Time.at(2))
  assert_equal(0.000001, Time.at(2) - Time.at(1, 999999))
  assert_equal(-1.5, Time.at(1) - Time.at(2, 500000))
  # more seconds than a 32 bit Float tells apart
  assert_equal(1.0, Time.at(1700000001) - Time.at(1700000000))
  assert_raise(FloatDomainError) { Time.at(0) - Float::NAN }
  assert_raise(FloatDomainError) { Time.at(0) - Float::INFINITY }
  assert_raise(FloatDomainError) { Time.at(0) - -Float::INFINITY }
end

assert('Time#<=>', '15.2.19.7.3') do
  t1 = Time.at(1300000000)
  t2 = Time.at(1400000000)
  t3 = Time.at(1500000000)

  assert_equal(1, t2 <=> t1)
  assert_equal(0, t2 <=> t2)
  assert_equal(-1, t2 <=> t3)
  assert_nil(t2 <=> nil)
end

assert('Time#asctime', '15.2.19.7.4') do
  assert_equal("Thu Mar  4 05:06:07 1982", Time.gm(1982,3,4,5,6,7).asctime)
end

assert('Time#ctime', '15.2.19.7.5') do
  assert_equal("Thu Oct 24 15:26:47 2013", Time.gm(2013,10,24,15,26,47).ctime)
end

assert('Time#day', '15.2.19.7.6') do
  assert_equal(23, Time.gm(2012, 12, 23).day)
end

assert('Time#dst?', '15.2.19.7.7') do
  assert_not_predicate(Time.gm(2012, 12, 23).utc, :dst?)
end

assert('Time#getgm', '15.2.19.7.8') do
  assert_equal("Sun Mar 13 07:06:40 2011", Time.at(1300000000).getgm.asctime)
end

assert('Time#getlocal', '15.2.19.7.9') do
  t1 = Time.at(1300000000.0)
  t2 = Time.at(1300000000.0)
  t3 = t1.getlocal

  assert_equal(t1, t3)
  assert_equal(t3, t2.getlocal)
end

assert('Time#getutc', '15.2.19.7.10') do
  assert_equal("Sun Mar 13 07:06:40 2011", Time.at(1300000000).getutc.asctime)
end

assert('Time#gmt?', '15.2.19.7.11') do
  assert_predicate(Time.at(1300000000).utc, :gmt?)
end

# ATM not implemented
# assert('Time#gmt_offset', '15.2.19.7.12') do

assert('Time#gmtime', '15.2.19.7.13') do
  t = Time.now
  assert_predicate(t.gmtime, :gmt?)
  assert_predicate(t, :gmt?)
end

# ATM not implemented
# assert('Time#gmtoff', '15.2.19.7.14') do

assert('Time#hour', '15.2.19.7.15') do
  assert_equal(7, Time.gm(2012, 12, 23, 7, 6).hour)
end

# ATM doesn't really work
# assert('Time#initialize', '15.2.19.7.16') do

assert('Time#initialize_copy', '15.2.19.7.17') do
  t = Time.at(7.0e6)
  assert_equal(t, t.clone)
end

assert('Time#localtime', '15.2.19.7.18') do
  t1 = Time.utc(2014, 5 ,6)
  t2 = Time.utc(2014, 5 ,6)
  t3 = t2.getlocal

  assert_equal(t3, t1.localtime)
  assert_equal(t3, t1)
end

assert('Time#mday', '15.2.19.7.19') do
  assert_equal(23, Time.gm(2012, 12, 23).mday)
end

assert('Time#min', '15.2.19.7.20') do
  assert_equal(6, Time.gm(2012, 12, 23, 7, 6).min)
end

assert('Time#mon', '15.2.19.7.21') do
  assert_equal(12, Time.gm(2012, 12, 23).mon)
end

assert('Time#month', '15.2.19.7.22') do
  assert_equal(12, Time.gm(2012, 12, 23).month)
end

assert('Times#sec', '15.2.19.7.23') do
  assert_equal(40, Time.gm(2012, 12, 23, 7, 6, 40).sec)
end

assert('Time#to_f', '15.2.19.7.24') do
  skip unless Object.const_defined?(:Float)
  assert_operator(2.0, :eql?, Time.at(2).to_f)
end

assert('Time#to_f before the epoch') do
  skip unless Object.const_defined?(:Float)
  t = begin
    Time.at(0, -1)
  rescue RangeError, ArgumentError
    skip "no Time before the epoch here"
  end
  assert_operator(-1.0e-6, :eql?, t.to_f)
end

assert('Time#to_i', '15.2.19.7.25') do
  assert_operator(2, :eql?, Time.at(2).to_i)
end

assert('Time#to_i wider than mrb_int') do
  skip unless Object.const_defined?(:Float)
  # -20 * 2**32 has zero low 32 bits, so a time_t truncated to a 32-bit
  # mrb_int reads back as 0
  sec = -4294967296.0 * 20
  t = begin
    Time.at(sec)
  rescue RangeError
    skip "time_t is not wider than 32 bits"
  end
  assert_equal(-753, t.utc.year)
  # A time outside mrb_int is a Bignum, and a build without mruby-bigint has
  # no Integer for it and raises rather than answering with a Float: `to_i`
  # gives back an integer or nothing.
  i = begin
    t.to_i
  rescue RangeError
    skip "no Integer here is wider than mrb_int"
  end
  assert_kind_of(Integer, i)
  assert_equal(sec, i.to_f)
end

assert('Time.at past the year a struct tm holds') do
  skip unless Object.const_defined?(:Float)
  begin
    Time.at(-4294967296.0 * 20)
  rescue RangeError
    skip "time_t is not wider than 32 bits"
  end
  # Time.utc refuses a year for which tm_year + 1900 is not an int, and
  # seconds landing past it are out of range the same way: #year read year
  # 2147484972 back as -2147482324 while #to_s still printed it.
  assert_equal(36812, Time.at(1099511627776.0).utc.year)
  assert_raise(RangeError) { Time.at(6.77680180379136e16) }
end

assert('Time#usec', '15.2.19.7.26') do
  assert_equal(0, Time.at(1300000000).usec)
  skip unless Object.const_defined?(:Float)
  assert_equal(0, Time.at(1300000000.0).usec)
end

assert('Time.utc with a year far from the epoch') do
  # counted, not walked a year at a time (seconds for a billion years)
  [1_000_000_000, -1_000_000_000].each do |year|
    begin
      t = Time.utc(year, 3, 1)
    rescue ArgumentError, RangeError
      # RangeError: gmtime() refuses the time, as on Windows
      skip "time_t or the C library does not reach year #{year}"
    end
    assert_equal year, t.year
    assert_equal 3, t.month
    assert_equal 1, t.day
  end
end

assert('Time#utc', '15.2.19.7.27') do
  t = Time.now
  assert_predicate(t.utc, :gmt?)
  assert_predicate(t, :gmt?)
end

assert('Time#utc?', '15.2.19.7.28') do
  assert_predicate(Time.at(1300000000).utc, :utc?)
end

assert('Time#utc_offset, #gmt_offset, #gmtoff', '15.2.19.7.12, 15.2.19.7.14, 15.2.19.7.29') do
  # UTC times should have zero offset
  utc_time = Time.utc(2000, 1, 1)
  assert_equal(0, utc_time.utc_offset)

  # Local times should return integer offsets in seconds
  local_time = Time.local(2000, 1, 1)
  assert_kind_of(Integer, local_time.utc_offset)

  # Test that offset values make sense (should be multiple of 900 seconds = 15 minutes)
  assert_equal(0, local_time.utc_offset % 900)

  # All three methods should be aliases returning identical values
  assert_equal(utc_time.utc_offset, utc_time.gmt_offset)
  assert_equal(utc_time.utc_offset, utc_time.gmtoff)
  assert_equal(local_time.utc_offset, local_time.gmt_offset)
  assert_equal(local_time.utc_offset, local_time.gmtoff)

  # The offset is positive east of UTC: the wall clock read as UTC is ahead of the real time
  [local_time, Time.local(2000, 7, 1, 12), Time.at(0), Time.at(1300000000)].each do |t|
    wall_clock = Time.utc(t.year, t.mon, t.day, t.hour, t.min, t.sec)
    assert_equal(wall_clock.to_i - t.to_i, t.utc_offset)
  end

  # the wall clock of the last second of a 32-bit time_t may not fit in one
  assert_operator(Time.at(2147483647).utc_offset.abs, :<=, 86400)
end

assert('Time#nsec, #tv_nsec') do
  # Test nanosecond methods exist and return integers
  t = Time.now
  assert_kind_of(Integer, t.nsec)
  assert_kind_of(Integer, t.tv_nsec)

  # nsec and tv_nsec should be aliases
  assert_equal(t.nsec, t.tv_nsec)

  # Nanoseconds should be in valid range (0-999999999)
  assert_operator(t.nsec, :>=, 0)
  assert_operator(t.nsec, :<=, 999999999)

  # Test with Time.at using microseconds
  t1 = Time.at(1000000000, 123456)
  assert_equal(123456000, t1.nsec)  # 123456 usec = 123456000 nsec
  assert_equal(123456, t1.usec)     # usec should still work

  # Test that usec == nsec/1000
  assert_equal(t1.usec, t1.nsec / 1000)

  # Test nanosecond precision in comparisons
  t2 = Time.at(1000000000, 123457)
  assert_equal(123457000, t2.nsec)
  assert_not_equal(t1, t2)  # Different nanoseconds should not be equal
  assert_operator(t1, :<, t2)  # t1 should be less than t2
end

assert('Time#wday', '15.2.19.7.30') do
  assert_equal(0, Time.gm(2012, 12, 23).wday)
end

assert('Time#yday', '15.2.19.7.31') do
  assert_equal(358, Time.gm(2012, 12, 23).yday)
end

assert('Time#year', '15.2.19.7.32') do
  assert_equal(2012, Time.gm(2012, 12, 23).year)
end

assert('Time#zone', '15.2.19.7.33') do
  assert_equal('UTC', Time.at(1300000000).utc.zone)
end

# Not ISO specified

assert('Time#hash agrees with equality across timezones') do
  utc = Time.at(0).utc
  local = Time.at(0).localtime
  assert_equal utc, local
  assert_equal utc.hash, local.hash
end

assert('Time#utc and #localtime of a frozen Time') do
  assert_raise(FrozenError) { Time.utc(2020).freeze.localtime }
  assert_raise(FrozenError) { Time.local(2020).freeze.utc }
  # nothing changes where the zone is the one asked for
  assert_nothing_raised { Time.utc(2020).freeze.utc }
  assert_nothing_raised { Time.local(2020).freeze.localtime }
end

assert('Time#initialize and #initialize_copy of a frozen Time') do
  t = Time.at(0).freeze
  assert_raise(FrozenError) { t.__send__(:initialize, 2020) }
  assert_raise(FrozenError) { t.__send__(:initialize_copy, Time.at(1)) }
end

assert('Time#to_s') do
  assert_equal("2003-04-05 06:07:08 UTC", Time.gm(2003,4,5,6,7,8,9).to_s)
end

assert('Time#inspect') do
  assert_match("2013-10-28 16:27:48 [+-][0-9][0-9][0-9][0-9]",
               Time.local(2013,10,28,16,27,48).inspect)
  assert_equal("2013-10-28 16:27:48.5 UTC", Time.gm(2013,10,28,16,27,48,500000).inspect)
  assert_equal("2013-10-28 16:27:48.000009 UTC", Time.gm(2013,10,28,16,27,48,9).inspect)
  assert_match("2013-10-28 16:27:48.12 [+-]*", Time.local(2013,10,28,16,27,48,120000).inspect)
end

assert('Time#to_s and #inspect with a year below 1000') do
  begin
    t = Time.gm(999, 1, 2, 3, 4, 5, 500000)
    u = Time.gm(7, 12, 30)
    v = Time.gm(-5, 2, 3)
  rescue ArgumentError, RangeError
    skip "time_t or the C library does not reach these years"
  end
  assert_equal "0999-01-02 03:04:05 UTC", t.to_s
  assert_equal "0999-01-02 03:04:05.5 UTC", t.inspect
  assert_equal "0007-12-30 00:00:00 UTC", u.to_s
  assert_equal "-0005-02-03 00:00:00 UTC", v.to_s
  assert_equal "1000-01-01 00:00:00 UTC", Time.gm(1000).to_s
end

assert('day of week methods') do
  t = Time.gm(2012, 12, 24)
  assert_false t.sunday?
  assert_true t.monday?
  assert_false t.tuesday?
  assert_false t.wednesday?
  assert_false t.thursday?
  assert_false t.friday?
  assert_false t.saturday?
end

assert('2000 times 500us make a second') do
  t = Time.utc 2015
  2000.times do
    t += 0.0005
  end
  assert_equal(0, t.usec)
end
