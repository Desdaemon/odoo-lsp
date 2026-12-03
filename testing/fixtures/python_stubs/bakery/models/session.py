from odoo import models


class Session(models.Model):
    _name = 'bakery.session'

    def session_info(self):

#^typed
        result = super().session_info()
        return result
