from odoo import models


class Zester(models.Model):
    _name = 'bakery.zester'

    def zest(self):
        peel = 'lemon'
        return peel.spl
