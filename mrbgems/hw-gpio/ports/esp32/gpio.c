#include "driver/gpio.h"
#include <mruby/gpio.h>

int
mrb_gpio_init(uint8_t pin)
{
  if (pin >= GPIO_NUM_MAX || !GPIO_IS_VALID_GPIO(pin)) return -1;
  return (gpio_reset_pin(pin) == ESP_OK) ? 0 : -1;
}

void
mrb_gpio_set_dir(uint8_t pin, uint8_t flags)
{
  if (flags & MRB_GPIO_IN) {
    gpio_set_direction(pin, GPIO_MODE_INPUT);
  }
  else if (flags & MRB_GPIO_OUT) {
    gpio_set_direction(pin, GPIO_MODE_OUTPUT);
  }
  /* HIGH_Z: not yet implemented */
}

void
mrb_gpio_pull_up(uint8_t pin)
{
  gpio_pullup_en(pin);
}

void
mrb_gpio_pull_down(uint8_t pin)
{
  gpio_pulldown_en(pin);
}

void
mrb_gpio_open_drain(uint8_t pin)
{
  /* not yet implemented */
}

int
mrb_gpio_read(uint8_t pin)
{
  return gpio_get_level(pin);
}

void
mrb_gpio_write(uint8_t pin, uint8_t val)
{
  gpio_set_level(pin, val);
}
