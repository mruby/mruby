#include <mruby.h>
#include <mruby/presym.h>
#include <mruby/variable.h>
#include <mruby/pwm.h>
#include <math.h>

static uint32_t
pwm_pin(mrb_state *mrb, mrb_int pin)
{
  if (pin < 0 || UINT8_MAX < pin) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "pin out of range (%i)", pin);
  }
  return (uint32_t)pin;
}

/* 0 stops the output */
static mrb_float
check_freq(mrb_state *mrb, mrb_float freq)
{
  if (!isfinite(freq) || freq < 0.0) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid frequency (%f)", freq);
  }
  return freq;
}

static mrb_float
clamp_duty(mrb_state *mrb, mrb_float duty)
{
  if (isnan(duty)) mrb_raise(mrb, E_ARGUMENT_ERROR, "duty is NaN");
  if (duty < 0.0) return 0.0;
  if (duty > 100.0) return 100.0;
  return duty;
}

static mrb_value
mrb_pwm_m_init(mrb_state *mrb, mrb_value self)
{
  mrb_int pin;
  mrb_get_args(mrb, "i", &pin);
  mrb_pwm_status st = mrb_pwm_init(pwm_pin(mrb, pin));
  if (st == MRB_PWM_ERROR_NO_CHANNEL) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "no free PWM channel");
  }
  if (st != MRB_PWM_OK) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unsupported pin (%i)", pin);
  }
  return mrb_nil_value();
}

static void
apply_freq_duty(mrb_state *mrb, mrb_value self)
{
  uint32_t pin = pwm_pin(mrb, mrb_as_int(mrb, mrb_iv_get(mrb, self, MRB_IVSYM(pin))));
  mrb_float freq = check_freq(mrb, mrb_as_float(mrb, mrb_iv_get(mrb, self, MRB_IVSYM(frequency))));
  mrb_float duty = clamp_duty(mrb, mrb_as_float(mrb, mrb_iv_get(mrb, self, MRB_IVSYM(duty))));
  /* a zero frequency has no period to set */
  if (freq > 0.0) mrb_pwm_set_freq_duty(pin, (float)freq, (float)duty);
  mrb_pwm_set_enabled(pin, freq > 0.0);
}

/* PWM#frequency(freq) */
static mrb_value
mrb_pwm_m_frequency(mrb_state *mrb, mrb_value self)
{
  mrb_float freq;
  mrb_get_args(mrb, "f", &freq);
  check_freq(mrb, freq);
  mrb_iv_set(mrb, self, MRB_IVSYM(frequency), mrb_float_value(mrb, freq));
  apply_freq_duty(mrb, self);
  return mrb_float_value(mrb, freq);
}

/* PWM#period_us(us) */
static mrb_value
mrb_pwm_m_period_us(mrb_state *mrb, mrb_value self)
{
  mrb_int us;
  mrb_get_args(mrb, "i", &us);
  if (us <= 0) mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid period (%i)", us);
  mrb_float freq = 1000000.0 / us;
  mrb_iv_set(mrb, self, MRB_IVSYM(frequency), mrb_float_value(mrb, freq));
  apply_freq_duty(mrb, self);
  return mrb_float_value(mrb, freq);
}

/* PWM#duty(pct) */
static mrb_value
mrb_pwm_m_duty(mrb_state *mrb, mrb_value self)
{
  mrb_float duty;
  mrb_get_args(mrb, "f", &duty);
  duty = clamp_duty(mrb, duty);
  mrb_iv_set(mrb, self, MRB_IVSYM(duty), mrb_float_value(mrb, duty));
  apply_freq_duty(mrb, self);
  return mrb_float_value(mrb, duty);
}

/* PWM#pulse_width_us(us) */
static mrb_value
mrb_pwm_m_pulse_width_us(mrb_state *mrb, mrb_value self)
{
  mrb_int pw;
  mrb_get_args(mrb, "i", &pw);
  mrb_float freq = mrb_as_float(mrb, mrb_iv_get(mrb, self, MRB_IVSYM(frequency)));
  mrb_float duty = clamp_duty(mrb, (mrb_float)pw / 10000.0 * freq);
  mrb_iv_set(mrb, self, MRB_IVSYM(duty), mrb_float_value(mrb, duty));
  apply_freq_duty(mrb, self);
  return mrb_float_value(mrb, duty);
}

void
mrb_hw_pwm_gem_init(mrb_state *mrb)
{
  struct RClass *cls = mrb_define_class_id(mrb, MRB_SYM(PWM), mrb->object_class);
  mrb_define_method_id(mrb, cls, MRB_SYM(__init), mrb_pwm_m_init, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(frequency), mrb_pwm_m_frequency, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(period_us), mrb_pwm_m_period_us, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(duty), mrb_pwm_m_duty, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, cls, MRB_SYM(pulse_width_us), mrb_pwm_m_pulse_width_us, MRB_ARGS_REQ(1));
}

void
mrb_hw_pwm_gem_final(mrb_state *mrb)
{
}
