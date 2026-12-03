from odoo.addons.base_module.controllers.main import CustomController
#                                                    ^def base_module/controllers/main.py:4:1

from odoo.addons.base_module.controllers.main import CustomController as MyBaseController
#                                                                        ^def base_module/controllers/main.py:4:1

from odoo.addons.nonexistent_module.controllers.main import MissingController
#                                                           ^diag Cannot resolve import 'MissingController'

from odoo.addons.base_module.controllers.missing import AnotherMissingController
#                                                       ^diag Cannot resolve import 'AnotherMissingController'


class ExtendedController(CustomController):
    #                    ^def base_module/controllers/main.py:4:1
#    ^controller_class
    ...


class ExtendedControllerWithBase(MyBaseController):
    #                            ^def base_module/controllers/main.py:4:1
    ...
