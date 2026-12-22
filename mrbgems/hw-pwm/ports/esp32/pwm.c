#include "driver/gpio.h"
#include "driver/ledc.h"
#include <mruby/pwm.h>

#define DUTY_RESOLUTION LEDC_TIMER_14_BIT

/* channel + 1 per GPIO, so the zero of a fresh array means none */
static int8_t channel_for_gpio[GPIO_NUM_MAX];
static int next_channel;

static int
gpio_channel(uint32_t gpio)
{
  if (gpio >= GPIO_NUM_MAX) return -1;
  return channel_for_gpio[gpio] - 1;
}

mrb_pwm_status
mrb_pwm_init(uint32_t gpio)
{
  /* an input-only pin is a bad pin even when no channel is free */
  if (gpio >= GPIO_NUM_MAX || !GPIO_IS_VALID_OUTPUT_GPIO(gpio)) {
    return MRB_PWM_ERROR_PIN;
  }
  if (channel_for_gpio[gpio] != 0) return MRB_PWM_OK;  /* already set up */
  if (next_channel >= LEDC_CHANNEL_MAX) return MRB_PWM_ERROR_NO_CHANNEL;

  ledc_timer_config_t timer_cfg = {
    .speed_mode = LEDC_LOW_SPEED_MODE,
    .timer_num = LEDC_TIMER_0,
    .duty_resolution = DUTY_RESOLUTION,
    .freq_hz = 1000,
    .clk_cfg = LEDC_AUTO_CLK,
  };
  ledc_timer_config(&timer_cfg);

  ledc_channel_config_t ch_cfg = {
    .gpio_num = gpio,
    .speed_mode = LEDC_LOW_SPEED_MODE,
    .channel = next_channel,
    .timer_sel = LEDC_TIMER_0,
    .intr_type = LEDC_INTR_DISABLE,
    .duty = 0,
    .hpoint = 0,
  };
  /* the driver refuses a pin that cannot be an output */
  if (ledc_channel_config(&ch_cfg) != ESP_OK) return MRB_PWM_ERROR_PIN;

  channel_for_gpio[gpio] = (int8_t)(++next_channel);
  return MRB_PWM_OK;
}

void
mrb_pwm_set_freq_duty(uint32_t gpio, float frequency, float duty)
{
  int ch = gpio_channel(gpio);
  if (ch < 0) return;
  if (!(frequency > 0.0f)) return;
  if (frequency > 4294967040.0f) frequency = 4294967040.0f;  /* fits uint32_t */

  ledc_set_freq(LEDC_LOW_SPEED_MODE, LEDC_TIMER_0, (uint32_t)frequency);

  uint32_t max_duty = (1 << DUTY_RESOLUTION) - 1;
  uint32_t d = (uint32_t)(duty * max_duty / 100.0f);
  ledc_set_duty(LEDC_LOW_SPEED_MODE, ch, d);
  ledc_update_duty(LEDC_LOW_SPEED_MODE, ch);
}

void
mrb_pwm_set_enabled(uint32_t gpio, bool enabled)
{
  int ch = gpio_channel(gpio);
  if (ch < 0) return;
  if (!enabled) {
    ledc_stop(LEDC_LOW_SPEED_MODE, ch, 0);
  }
}
