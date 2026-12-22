#ifndef MRUBY_PWM_H
#define MRUBY_PWM_H

#include <stdint.h>
#include <stdbool.h>
#include <mruby/common.h>

MRB_BEGIN_DECL

typedef enum {
  MRB_PWM_OK               =  0,
  MRB_PWM_ERROR_PIN        = -1,  /* the port does not support the pin */
  MRB_PWM_ERROR_NO_CHANNEL = -2,  /* all channels are in use */
} mrb_pwm_status;

/* HAL functions - implemented in ports/<platform>/pwm.c */
mrb_pwm_status mrb_pwm_init(uint32_t pin);
void mrb_pwm_set_freq_duty(uint32_t pin, float frequency, float duty);
void mrb_pwm_set_enabled(uint32_t pin, bool enabled);

MRB_END_DECL

#endif /* MRUBY_PWM_H */
