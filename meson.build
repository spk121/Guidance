project('guidance', 'c',
          version: '0.2.1',
    meson_version: '>= 0.50.0',
  default_options: [ 'warning_level=2',
                     'c_std=c2x',
                   ],
)

# Sanitizers are not forced on.  Enable them with meson's built-in
# option, e.g. `meson setup -Db_sanitize=address,undefined _build`.
cc = meson.get_compiler('c')
add_project_arguments(cc.get_supported_arguments([
  '-fstack-protector-strong',
  '-fstack-clash-protection',
  '-fcf-protection',
  '-Werror=shadow',
  '-Werror=incompatible-pointer-types',
  '-Werror=implicit-function-declaration',
  '-fexceptions',
]), language: 'c')

if get_option('analyzer')
  add_project_arguments(cc.get_supported_arguments(['-fanalyzer']),
                        language: 'c')
endif

i18n = import('i18n')

config_h = configuration_data()
config_h.set_quoted('PACKAGE_VERSION', meson.project_version())
config_h.set_quoted('GETTEXT_PACKAGE', 'guidance')
config_h.set_quoted('LOCALEDIR', join_paths(get_option('prefix'), get_option('localedir')))
# ptsname_r is in POSIX from 2024, and was GNU's before.
config_h.set('HAVE_MALLOC_TRIM',
             cc.has_function('malloc_trim', prefix: '#include <malloc.h>'))
config_h.set('HAVE_PTSNAME_R',
             cc.has_function('ptsname_r',
                             prefix: '#define _GNU_SOURCE\n#include <stdlib.h>'))
configure_file(
  output: 'guidance-config.h',
  configuration: config_h,
)
config_inc = include_directories('.')


subdir('data')
subdir('src')
subdir('tests')
subdir('po')

meson.add_install_script('build-aux/meson/postinstall.py')
