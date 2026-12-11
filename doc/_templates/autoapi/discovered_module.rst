{#
Delegate member discovery to Sphinx autodoc: AutoAPI's default template only
documents members listed in __all__ or __api__, which PSyclone does not define.
#}
{{ '=' * (node.name|length + 4) }}
``{{ node.name }}``
{{ '=' * (node.name|length + 4) }}

{#
Document public members, including those without docstrings, in source order.
Show each class's base classes. Imported classes and functions are excluded
by default, so they are documented in their defining modules.
#}
.. automodule:: {{ node.name }}
   :members:
   :undoc-members:
   :inheritance-diagram:
   :member-order: bysource

{# Keep child module pages reachable even when a package defines no members.
   Test pages are excluded in conf.py and must not appear in the toctree. #}
{% if subnodes %}
Submodules
==========

.. toctree::
{% for item in subnodes if item.name != 'psyclone.tests' %}
   {{ item.name }}
{% endfor %}
{% endif %}
