from collections import OrderedDict
#                                  ^import
from odoo import models


class Shelf(models.Model):
    _name = 'bakery.shelf'

    def stock(self):
        return OrderedDict(), defaultdi
        #                            ^cursor
