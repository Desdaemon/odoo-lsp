from odoo import models


class Scale(models.Model):
    _name = 'bakery.scale'

    def weigh(self):
        import os.
        #         ^cursor
