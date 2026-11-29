import collections
import collections as coll

from odoo import models


class Strainer(models.Model):
    _name = 'bakery.strainer'

    def rinse(self):
        return collections.ab
        #                    ^submodule

    def drain(self):
        return coll.ab
        #             ^aliased_head
