import collections.abc

from odoo import models

os = 1


class Colander(models.Model):
    _name = 'bakery.colander'

    def drain(self):
        return collections.abc.Iterat
        #                            ^typed_member

    def strain(self):
        return collections.abc.
        #                      ^trailing_dot

    def sift(self):
        return os.path.
        #              ^shadowed_head

    def rinse(self):
        return collections.ab
        #                    ^imported_submodule
