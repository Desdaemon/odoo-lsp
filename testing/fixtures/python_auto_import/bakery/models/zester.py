from odoo import models


class Zester(models.Model):
    _name = 'bakery.zester'

    def zest(self):
        peel = 'lemon'
        return peel.spl

    def twist(self):
        return self.env['bakery.zester'].ze
