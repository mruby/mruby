#include "pico/stdlib.h"
#include "hardware/pwm.h"
#include <mruby/pwm.h>

#define APB_CLK_FREQ 125000000
#define CLK_DIV      100.0f

/* The pico-sdk gpio functions index the bank registers by pin unchecked
   in release builds.  Only mrb_pwm_init() can report a bad pin, so the
   other functions ignore one past the bank. */
#define PIN_CHECK(pin) if ((pin) >= NUM_BANK0_GPIOS) return

mrb_pwm_status
mrb_pwm_init(uint32_t pin)
{
  PIN_CHECK(pin) MRB_PWM_ERROR_PIN;
  gpio_set_function(pin, GPIO_FUNC_PWM);
  uint slice = pwm_gpio_to_slice_num(pin);
  pwm_set_clkdiv(slice, CLK_DIV);
  return MRB_PWM_OK;
}

void
mrb_pwm_set_freq_duty(uint32_t pin, float frequency, float duty)
{
  PIN_CHECK(pin);
  if (!(frequency > 0.0f)) return;
  uint slice = pwm_gpio_to_slice_num(pin);
  uint channel = pwm_gpio_to_channel(pin);
  /* a float out of the range of uint16_t converts to undefined values,
     so clamp the counter top to what the 16-bit counter can hold */
  float top = APB_CLK_FREQ / CLK_DIV / frequency;
  if (top < 1.0f) top = 1.0f;
  if (top > 65535.0f) top = 65535.0f;
  uint16_t wrap = (uint16_t)top;
  pwm_set_wrap(slice, wrap);
  if (duty < 0.0f) duty = 0.0f;
  if (duty > 100.0f) duty = 100.0f;
  uint16_t level = (uint16_t)(wrap * duty / 100.0f);
  pwm_set_chan_level(slice, channel, level);
}

void
mrb_pwm_set_enabled(uint32_t pin, bool enabled)
{
  PIN_CHECK(pin);
  uint slice = pwm_gpio_to_slice_num(pin);
  pwm_set_enabled(slice, enabled);
}
