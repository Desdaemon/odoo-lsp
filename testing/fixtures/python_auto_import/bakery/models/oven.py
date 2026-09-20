from odoo import models


class Oven(models.Model):
    _name = 'bakery.oven'

    def heat(self):
        return typing
