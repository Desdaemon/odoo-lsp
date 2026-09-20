from collections import OrderedDict
from odoo import models


class Shelf(models.Model):
    _name = 'bakery.shelf'

    def stock(self):
        return OrderedDict(), defaultdi
