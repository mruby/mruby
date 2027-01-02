assert('Time#strftime') do
  t = Time.now
  assert_true t.respond_to?(:strftime)
end

assert('Time#strftime with basic formats') do
  t = Time.gm(2023, 12, 25, 10, 30, 45)

  assert_equal '2023', t.strftime('%Y')
  assert_equal '23', t.strftime('%y')
  assert_equal '12', t.strftime('%m')
  assert_equal '25', t.strftime('%d')
  assert_equal '10', t.strftime('%H')
  assert_equal '30', t.strftime('%M')
  assert_equal '45', t.strftime('%S')
end

assert('Time#strftime with combined formats') do
  t = Time.gm(2023, 12, 25, 10, 30, 45)

  assert_equal '2023-12-25', t.strftime('%Y-%m-%d')
  assert_equal '10:30:45', t.strftime('%H:%M:%S')
  assert_equal '2023-12-25 10:30:45', t.strftime('%Y-%m-%d %H:%M:%S')
end

assert('Time#strftime with weekday formats') do
  # 2023-12-25 is Monday
  t = Time.gm(2023, 12, 25)

  result = t.strftime('%A')
  assert_true result.include?('Mon') || result == 'Monday'

  result = t.strftime('%a')
  assert_true result.length >= 2

  assert_equal '1', t.strftime('%w')  # Monday is day 1
end

assert('Time#strftime with month formats') do
  t = Time.gm(2023, 12, 25)

  result = t.strftime('%B')
  assert_true result.include?('Dec') || result == 'December'

  result = t.strftime('%b')
  assert_true result.length >= 2
end

assert('Time#strftime with literal percent') do
  t = Time.gm(2023, 12, 25)

  assert_equal '%', t.strftime('%%')
  assert_equal '100%', t.strftime('100%%')
  assert_equal '2023%12', t.strftime('%Y%%%m')
end

assert('Time#strftime with empty format') do
  t = Time.now

  assert_equal '', t.strftime('')
end

assert('Time#strftime with no format specifiers') do
  t = Time.now

  assert_equal 'hello', t.strftime('hello')
  assert_equal 'test123', t.strftime('test123')
end

assert('Time#strftime with NUL byte') do
  t = Time.gm(2023, 12, 25)

  result = t.strftime("foo\0bar")
  assert_equal 7, result.length
  assert_equal 'f', result[0]
  assert_equal 'o', result[1]
  assert_equal 'o', result[2]
  assert_equal "\0", result[3]
  assert_equal 'b', result[4]
  assert_equal 'a', result[5]
  assert_equal 'r', result[6]
end

assert('Time#strftime with NUL and format specifiers') do
  t = Time.gm(2023, 12, 25)

  result = t.strftime("year\0%Y")
  assert_true result.length >= 9  # "year\0" (5) + "2023" (4)
  assert_true result.include?("\0")
  # Check last 4 characters are "2023"
  assert_equal '2023', result[-4, 4]
end

assert('Time#strftime with multiple NULs') do
  t = Time.now

  result = t.strftime("\0\0")
  assert_equal 2, result.length
  assert_equal "\0\0", result
end

assert('Time#strftime with NUL at beginning') do
  t = Time.gm(2023, 1, 1)

  result = t.strftime("\0%Y")
  assert_equal 5, result.length
  assert_equal "\0", result[0]
  assert_equal '2023', result[1, 4]
end

assert('Time#strftime with NUL at end') do
  t = Time.gm(2023, 1, 1)

  result = t.strftime("%Y\0")
  assert_equal 5, result.length
  assert_equal '2023', result[0, 4]
  assert_equal "\0", result[4]
end

assert('Time#strftime preserves timezone') do
  t_utc = Time.utc(2023, 1, 1, 12, 0, 0)
  t_local = Time.local(2023, 1, 1, 12, 0, 0)

  # Both should format their time correctly
  assert_equal '12', t_utc.strftime('%H')
  assert_equal '12', t_local.strftime('%H')
end

assert('Time#strftime with %s and %z') do
  # the zone the test runs in must not show in a UTC time
  utc = Time.gm(2023, 6, 15, 14, 23, 7)
  assert_equal utc.to_i.to_s, utc.strftime('%s')
  assert_equal '+0000', utc.strftime('%z')
  assert_equal '14:23 +0000', utc.strftime('%H:%M %z')
  assert_equal '%s %z %+0000', utc.strftime('%%s %%z %%%z')
  assert_equal "+0000\0+0000", utc.strftime("%z\0%z")

  [[1970, 1, 2], [2000, 2, 29], [2000, 3, 1], [2024, 2, 29, 12],
   [2024, 12, 31], [2025, 1, 1], [2038, 1, 19, 3, 14, 7]].each do |a|
    t = Time.gm(*a)
    assert_equal t.to_i.to_s, t.strftime('%s')
  end

  # an epoch that Integer may not hold
  far = begin
    Time.gm(2100)
  rescue ArgumentError, RangeError
    nil                         # nor may time_t
  end
  assert_equal '4102444800 2100', far.strftime('%s %Y') if far
end

assert('Time#strftime with %Z') do
  utc = Time.gm(2023, 6, 15, 14, 23, 7)
  assert_equal 'UTC', utc.strftime('%Z')
  assert_equal utc.zone, utc.strftime('%Z')
  assert_equal '14:23 UTC +0000', utc.strftime('%H:%M %Z %z')
  assert_equal '%Z UTC', utc.strftime('%%Z %Z')
  assert_equal "UTC\0UTC", utc.strftime("%Z\0%Z")
  assert_equal 'UTC', Time.local(2023, 6, 15).utc.strftime('%Z')
end

assert('Time#strftime with %L and %N') do
  t = Time.gm(2023, 6, 15, 14, 23, 7, 45678)
  assert_equal '045', t.strftime('%L')
  assert_equal '045678000', t.strftime('%N')
  assert_equal '0 045 045678 045678000 045678000000', t.strftime('%1N %3N %6N %9N %12N')
  assert_equal '04567', t.strftime('%5L')
  assert_equal '07.045', t.strftime('%S.%L')
  assert_equal '%L %N L N', t.strftime('%%L %%N L N')
  assert_equal "045\0" + "045", t.strftime("%L\0%L")
  assert_equal '000', Time.gm(2023).strftime('%L')
  assert_equal '14:23:07.045', Time.local(2023, 6, 15, 14, 23, 7, 45678).strftime('%H:%M:%S.%L')
  assert_raise(ArgumentError) { t.strftime('%99999999999N') }

  # longer than the buffer for strftime(3)
  assert_equal '045678000' * 500, t.strftime('%N' * 500)
  assert_equal 4096, t.strftime('%4095N!').size

  # nsec is not asked for text
  def t.nsec; raise 'nsec'; end
  assert_equal '%L L N 2023', t.strftime('%%L L N %Y')
end

assert('Time#strftime with flags and a width') do
  t = Time.gm(2024, 2, 3, 4, 5, 6)

  assert_equal '3 4 5 6 34', t.strftime('%-d %-H %-M %-S %-j')
  assert_equal ' 3| 4| 34|0003', t.strftime('%_d|%_H|%_j|%04d')
  assert_equal '00003|    3|3', t.strftime('%5d|%_5d|%-5d')
  assert_equal ' 3|03|    3|3', t.strftime('%e|%0e|%5e|%-e')
  assert_equal ' 4| 4|04|4', t.strftime('%k|%l|%0k|%-l')
  assert_equal '002024|  2024|2024', t.strftime('%6Y|%_6Y|%-Y')
  assert_equal '0001706933106', t.strftime('%13s')
  assert_equal 'FEBRUARY FEB SAT', t.strftime('%^B %^b %#a')
  assert_equal '  Saturday|00Saturday|Saturday', t.strftime('%10A|%010A|%-10A')
  assert_equal 'AM am am AM   am', t.strftime('%p %P %#p %^P %4P')
  assert_equal '  2024-02-03|002024-02-03|04:05:06', t.strftime('%12F|%012F|%2T')
  assert_equal "  %|\n", t.strftime('%3%|%-n')
  assert_equal 'utc   UTC', t.strftime('%#Z %5Z')
  assert_equal "03\0" + "003", t.strftime("%0d\0%3d")

  # not a directive
  assert_equal '%:d %5-d %::::z', t.strftime('%:d %5-d %::::z')
  assert_equal '%3-N %:L 000', t.strftime('%3-N %:L %-3N')
  assert_raise(ArgumentError) { t.strftime('%99999999999d') }
  assert_raise(ArgumentError) { t.strftime('%5000d') }
end

assert('Time#strftime with a year below 1000') do
  begin
    t = Time.gm(999, 1, 2)
    u = Time.gm(-5, 2, 3)
    v = Time.gm(1000, 1, 1)
  rescue ArgumentError, RangeError
    skip "time_t or the C library does not reach these years"
  end
  assert_equal '0999 0999 09 0999-01-02', t.strftime('%Y %G %C %F')
  assert_equal '999  999 000999   0999-01-02', t.strftime('%-Y %_Y %6Y %12F')
  assert_equal '-0005 -0005-02-03', u.strftime('%Y %F')
  assert_equal '1000 1000-01-01', v.strftime('%Y %F')
end

assert('Time#strftime with %:z') do
  t = Time.gm(2024, 2, 3)
  assert_equal '+00:00 +00:00:00 +00', t.strftime('%:z %::z %:::z')
  assert_equal '+000000000|+000000:00|     +0:00', t.strftime('%10z|%10:z|%_10:z')
  assert_equal '-0000 -00:00', t.strftime('%-z %-:z')

  # the offset is not asked for text
  t = Time.local(2024, 2, 3)
  def t.utc_offset; raise 'utc_offset'; end
  assert_equal '%::::z %:z 2024', t.strftime('%::::z %%:z %Y')

  # an offset with seconds
  t = Time.local(2024, 2, 3)
  def t.utc_offset; 561; end
  assert_equal '+0009 +0009 +00:09 +00:09:21 +00:09:21', t.strftime('%z %0z %:z %::z %:::z')
  def t.utc_offset; -30; end
  assert_equal '-00:00 -00:00:30 -00:00:30', t.strftime('%:z %::z %:::z')
  def t.utc_offset; -12600; end
  assert_equal '-03:30 -03:30:00 -03:30|  -3:30', t.strftime('%:z %::z %:::z|%_7:z')

  t = Time.local(2024, 2, 3)
  z = t.strftime('%z')
  if z.size == 5
    assert_equal "#{z[0, 3]}:#{z[3, 2]}", t.strftime('%:z')
    assert_equal "#{z[0, 3]}:#{z[3, 2]}", t.strftime('%::z')[0, 6]
  end
end

assert('Time#strftime with various time components') do
  t = Time.gm(2023, 6, 15, 14, 23, 7)

  # Use portable format specifiers that work on all platforms
  assert_equal '06', t.strftime('%m')   # Month with leading zero (portable)
  assert_equal '15', t.strftime('%d')
  assert_equal '14', t.strftime('%H')
  assert_equal '23', t.strftime('%M')
  assert_equal '07', t.strftime('%S')
end

assert('Time#strftime argument type error') do
  t = Time.now

  assert_raise(TypeError) { t.strftime(123) }
  assert_raise(TypeError) { t.strftime(nil) }
end

assert('Time#strftime argument count error') do
  t = Time.now

  assert_raise(ArgumentError) { t.strftime }
  assert_raise(ArgumentError) { t.strftime('%Y', '%m') }
end
