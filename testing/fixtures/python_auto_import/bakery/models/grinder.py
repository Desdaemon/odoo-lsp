from odoo import models


class Grinder(models.Model):
    _name = 'bakery.grinder'

    def grind(self):
        from itertools import ch
        #                       ^cursor
