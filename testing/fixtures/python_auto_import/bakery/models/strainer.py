import collections
import collections as coll

from odoo import models


class Strainer(models.Model):
    _name = 'bakery.strainer'

    def rinse(self):
        return collections.ab

    def drain(self):
        return coll.ab
