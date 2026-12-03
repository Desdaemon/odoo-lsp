from odoo.addons import base_module
#                       ^complete base_module derived_module

from odoo.addons import base_module as first
#                                 ^complete base_module

from odoo.addons.base_module import controllers
#                                   ^complete controllers

from odoo.addons.base_module.controllers.main import CustomController
#                                                    ^complete CustomController

import odoo

odoo.addons.base_module.controllers
#                       ^complete controllers
#                       ^def base_module/controllers/__init__.py:1:1

from odoo.addons.base_module.controllers import main
#                                               ^def base_module/controllers/main.py:1:1

import odoo.addons.base_module
#                            ^complete odoo.addons.base_module
